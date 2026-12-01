//! Construction of Wave2 binary files from assembled programs.

use std::{collections::BTreeMap, fmt, str::FromStr};

use crate::AssembledProgram;

const MAGIC: &[u8; 4] = b"MWvm";

/// Binary container format versions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u8)]
pub enum BinaryVersion {
    /// Fixed header with single-byte memory and code offsets.
    V1 = 1,
    /// Magic and version followed by a sequence of typed, length-prefixed blocks.
    V2 = 2,
}

impl BinaryVersion {
    pub const LATEST: BinaryVersion = BinaryVersion::V2;
    pub const ALL: [BinaryVersion; 2] = [BinaryVersion::V1, BinaryVersion::V2];

    pub fn as_u8(self) -> u8 {
        self as u8
    }
}

impl Default for BinaryVersion {
    fn default() -> Self {
        Self::LATEST
    }
}

impl fmt::Display for BinaryVersion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "v{}", self.as_u8())
    }
}

impl FromStr for BinaryVersion {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let digits = s.strip_prefix(['v', 'V']).unwrap_or(s);
        Self::ALL
            .into_iter()
            .find(|version| digits.parse::<u8>() == Ok(version.as_u8()))
            .ok_or_else(|| format!("unknown binary version `{s}`, valid values are: v1, v2"))
    }
}

/// Block types used by [`BinaryVersion::V2`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum BlockType {
    /// Initial contents of the constant memory, as big-endian 16-bit words.
    Memory = 0x01,
    /// Program code, as big-endian 16-bit words.
    Code = 0x02,
    /// Code for a bank: the bank id as a big-endian 16-bit word followed by the
    /// words to place at the start of the banked memory aperture (0x0100) when selected.
    Bank = 0x03,
}

#[derive(Debug, thiserror::Error, PartialEq, Eq)]
pub enum BinaryError {
    #[error("{what} is too large for binary {version}: {size} bytes exceeds the limit of {limit}")]
    TooLarge {
        version: BinaryVersion,
        what: &'static str,
        size: usize,
        limit: usize,
    },
    #[error("binary {version} cannot store banks")]
    BanksUnsupported { version: BinaryVersion },
    #[error("invalid binary: {0}")]
    Malformed(String),
}

impl TryFrom<u8> for BlockType {
    type Error = BinaryError;

    fn try_from(value: u8) -> Result<Self, Self::Error> {
        match value {
            0x01 => Ok(BlockType::Memory),
            0x02 => Ok(BlockType::Code),
            0x03 => Ok(BlockType::Bank),
            other => Err(BinaryError::Malformed(format!(
                "unknown block type 0x{other:02x}"
            ))),
        }
    }
}

/// Parses a Wave2 binary file produced by [`build_binary`], in either format version.
pub fn parse_binary(bytes: &[u8]) -> Result<AssembledProgram, BinaryError> {
    if bytes.len() < 5 || &bytes[..4] != MAGIC {
        return Err(BinaryError::Malformed("missing MWvm magic".to_owned()));
    }
    match bytes[4] {
        1 => parse_v1(bytes),
        2 => parse_v2(&bytes[5..]),
        other => Err(BinaryError::Malformed(format!(
            "unknown binary version {other}"
        ))),
    }
}

fn words_from_bytes(data: &[u8]) -> Result<Vec<u16>, BinaryError> {
    if data.len() % 2 != 0 {
        return Err(BinaryError::Malformed(
            "word data has an odd number of bytes".to_owned(),
        ));
    }
    Ok(data
        .chunks_exact(2)
        .map(|pair| u16::from_be_bytes([pair[0], pair[1]]))
        .collect())
}

fn parse_v1(bytes: &[u8]) -> Result<AssembledProgram, BinaryError> {
    if bytes.len() < 7 {
        return Err(BinaryError::Malformed("truncated v1 header".to_owned()));
    }
    let header_len = bytes[5] as usize;
    let code_offset = bytes[6] as usize;
    if header_len > code_offset || code_offset > bytes.len() {
        return Err(BinaryError::Malformed(
            "v1 header offsets are out of range".to_owned(),
        ));
    }
    Ok(AssembledProgram {
        memory: words_from_bytes(&bytes[header_len..code_offset])?,
        code: words_from_bytes(&bytes[code_offset..])?,
        banks: BTreeMap::new(),
        source_map: BTreeMap::new(),
    })
}

fn parse_v2(mut blocks: &[u8]) -> Result<AssembledProgram, BinaryError> {
    let mut program = AssembledProgram {
        memory: Vec::new(),
        code: Vec::new(),
        banks: BTreeMap::new(),
        source_map: BTreeMap::new(),
    };
    let mut seen_memory = false;
    let mut seen_code = false;
    while !blocks.is_empty() {
        if blocks.len() < 5 {
            return Err(BinaryError::Malformed("truncated block header".to_owned()));
        }
        let kind = BlockType::try_from(blocks[0])?;
        let length = u32::from_be_bytes([blocks[1], blocks[2], blocks[3], blocks[4]]) as usize;
        let data = blocks[5..]
            .get(..length)
            .ok_or_else(|| BinaryError::Malformed("block exceeds the end of the file".to_owned()))?;
        blocks = &blocks[5 + length..];
        match kind {
            BlockType::Memory => {
                if seen_memory {
                    return Err(BinaryError::Malformed("duplicate memory block".to_owned()));
                }
                seen_memory = true;
                program.memory = words_from_bytes(data)?;
            }
            BlockType::Code => {
                if seen_code {
                    return Err(BinaryError::Malformed("duplicate code block".to_owned()));
                }
                seen_code = true;
                program.code = words_from_bytes(data)?;
            }
            BlockType::Bank => {
                if data.len() < 2 {
                    return Err(BinaryError::Malformed("bank block has no bank id".to_owned()));
                }
                let bank = u16::from_be_bytes([data[0], data[1]]);
                if program.banks.contains_key(&bank) {
                    return Err(BinaryError::Malformed(format!("duplicate bank {bank}")));
                }
                program.banks.insert(bank, words_from_bytes(&data[2..])?);
            }
        }
    }
    Ok(program)
}

/// Builds the binary representation of `program` in the given format `version`.
pub fn build_binary(
    version: BinaryVersion,
    program: &AssembledProgram,
) -> Result<Vec<u8>, BinaryError> {
    match version {
        BinaryVersion::V1 => build_v1(program),
        BinaryVersion::V2 => build_v2(program),
    }
}

fn words_to_bytes(words: &[u16]) -> Vec<u8> {
    words.iter().flat_map(|word| word.to_be_bytes()).collect()
}

fn build_v1(program: &AssembledProgram) -> Result<Vec<u8>, BinaryError> {
    const HEADER_LEN: usize = 7;
    if !program.banks.is_empty() {
        return Err(BinaryError::BanksUnsupported {
            version: BinaryVersion::V1,
        });
    }
    let memory = words_to_bytes(&program.memory);
    let code = words_to_bytes(&program.code);

    let code_offset = HEADER_LEN + memory.len();
    if code_offset > u8::MAX as usize {
        return Err(BinaryError::TooLarge {
            version: BinaryVersion::V1,
            what: "memory section",
            size: memory.len(),
            limit: u8::MAX as usize - HEADER_LEN,
        });
    }

    let mut buffer = Vec::with_capacity(code_offset + code.len());
    buffer.extend_from_slice(MAGIC);
    buffer.extend_from_slice(&[
        BinaryVersion::V1.as_u8(),
        HEADER_LEN as u8,
        code_offset as u8,
    ]);
    buffer.extend(memory);
    buffer.extend(code);
    Ok(buffer)
}

fn build_v2(program: &AssembledProgram) -> Result<Vec<u8>, BinaryError> {
    let mut buffer = Vec::new();
    buffer.extend_from_slice(MAGIC);
    buffer.push(BinaryVersion::V2.as_u8());

    if !program.memory.is_empty() {
        push_block(
            &mut buffer,
            BlockType::Memory,
            &words_to_bytes(&program.memory),
        )?;
    }
    push_block(&mut buffer, BlockType::Code, &words_to_bytes(&program.code))?;
    for (bank, words) in &program.banks {
        let data = [bank.to_be_bytes().to_vec(), words_to_bytes(words)].concat();
        push_block(&mut buffer, BlockType::Bank, &data)?;
    }
    Ok(buffer)
}

/// Appends a block as `type: u8`, `length: u32 (big-endian)`, followed by the data.
fn push_block(buffer: &mut Vec<u8>, kind: BlockType, data: &[u8]) -> Result<(), BinaryError> {
    let length = u32::try_from(data.len()).map_err(|_| BinaryError::TooLarge {
        version: BinaryVersion::V2,
        what: "block",
        size: data.len(),
        limit: u32::MAX as usize,
    })?;
    buffer.push(kind as u8);
    buffer.extend_from_slice(&length.to_be_bytes());
    buffer.extend_from_slice(data);
    Ok(())
}
