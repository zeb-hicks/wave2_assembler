//! Decoding of instruction words into assembler source. This mirrors the encoder in `codegen`.

use std::fmt::Write;

use crate::{codegen::FIRST_BANK_ID, AssembledProgram};

const OP_SYSTEM: u16 = 0x0;
const OP_WSELECT: u16 = 0x1;
const OP_MOVE: u16 = 0x4;
const OP_SWIZZLE: u16 = 0x5;
const OP_LOAD: u16 = 0x6;
const OP_STORE: u16 = 0x7;
const OP_MATH8: u16 = 0x8;
const OP_MATH16: u16 = 0x9;
const OP_SHIFT8: u16 = 0xA;
const OP_SHIFT16: u16 = 0xB;
const OP_BITOP: u16 = 0xC;
const OP_SPECOP: u16 = 0xD;

/// `mov ri.x, [ri.x+]`, followed by a literal offset word, is the `jmp` idiom.
const JMP_WORD: u16 = 0xFFD6;

const REGISTERS: [&str; 16] = [
    "c0", "c1", "c2", "c3", "c4", "c5", "c6", "c7", "r0", "r1", "r2", "r3", "r4", "r5", "r6", "ri",
];
const LANES: [char; 4] = ['x', 'y', 'z', 'w'];

/// Returns the assembler text for a single instruction word, or `None` when the word has no
/// assembler form and must be emitted as a raw `!xxxx` word.
pub fn decode_word(word: u16) -> Option<String> {
    let dst = (word >> 12) & 0xF;
    let src = (word >> 8) & 0xF;
    let extra = (word >> 4) & 0xF;
    let op = word & 0xF;
    match op {
        OP_SYSTEM => decode_system(dst, src, extra),
        OP_WSELECT => decode_wselect(dst, src, extra),
        OP_MOVE => decode_move(dst, src, extra),
        OP_SWIZZLE => decode_swizzle(dst, src, extra),
        OP_LOAD => decode_load(dst, src, extra),
        OP_STORE => decode_store(dst, src, extra),
        OP_MATH8 => decode_math(dst, src, extra, "b"),
        OP_MATH16 => decode_math(dst, src, extra, "w"),
        OP_SHIFT8 => decode_shift(dst, src, extra, "b"),
        OP_SHIFT16 => decode_shift(dst, src, extra, "w"),
        OP_BITOP => decode_bitop(dst, src, extra),
        OP_SPECOP => decode_specop(dst, src, extra),
        _ => None,
    }
}

/// Disassembles a sequence of code words into one line of assembler source per instruction.
pub fn disassemble(words: &[u16]) -> Vec<String> {
    let mut lines = Vec::new();
    let mut index = 0;
    while index < words.len() {
        let word = words[index];
        if word == JMP_WORD && index + 1 < words.len() {
            lines.push(format!("jmp ${:04x}", words[index + 1]));
            index += 2;
            continue;
        }
        lines.push(decode_word(word).unwrap_or_else(|| format!("!{word:04x}")));
        index += 1;
    }
    lines
}

/// Renders `program` as assembler source that assembles back to the same memory, code and banks.
pub fn decompile(program: &AssembledProgram) -> String {
    let mut out = String::new();
    if !program.memory.is_empty() {
        out.push_str(".memory\n");
        push_hex_words(&mut out, &program.memory);
    }
    out.push_str(".code\n");
    push_lines(&mut out, &program.code);
    for (&bank_id, words) in &program.banks {
        match bank_id
            .checked_sub(FIRST_BANK_ID)
            .filter(|bank| *bank <= u8::MAX as u16)
        {
            Some(bank) => {
                let _ = writeln!(out, ".bank {bank}");
                push_lines(&mut out, words);
            }
            None => {
                let _ = writeln!(out, "; bank id 0x{bank_id:04x} has no source form, skipped");
            }
        }
    }
    out
}

fn push_lines(out: &mut String, words: &[u16]) {
    for line in disassemble(words) {
        out.push_str(&line);
        out.push('\n');
    }
}

fn push_hex_words(out: &mut String, words: &[u16]) {
    for chunk in words.chunks(16) {
        let line: Vec<String> = chunk.iter().map(|word| format!("{word:04x}")).collect();
        out.push_str(&line.join(" "));
        out.push('\n');
    }
}

/// Parses whitespace-separated hex words. Text after `;` on a line is ignored.
pub fn parse_hex_words(text: &str) -> Result<Vec<u16>, String> {
    let mut digits: Vec<char> = Vec::new();
    for c in text
        .lines()
        .filter_map(|line| line.split(';').next())
        .flat_map(str::chars)
        .filter(|c| !c.is_whitespace())
    {
        if !c.is_ascii_hexdigit() {
            return Err(format!("invalid character `{c}` in hex input"));
        }
        digits.push(c);
    }
    if digits.len() % 4 != 0 {
        return Err(format!(
            "hex input has {} digits, expected a whole number of 4-digit words",
            digits.len()
        ));
    }
    Ok(digits
        .chunks_exact(4)
        .map(|word| {
            let text: String = word.iter().collect();
            u16::from_str_radix(&text, 16).expect("hex digits")
        })
        .collect())
}

fn reg(index: u16) -> &'static str {
    REGISTERS[index as usize]
}

fn is_writable(index: u16) -> bool {
    index >= 8
}

/// Selector for an explicit lane bitmask, as used by `SetSelector`.
fn lane_mask(mask: u16) -> String {
    LANES
        .iter()
        .enumerate()
        .filter(|(bit, _)| mask & (1 << bit) != 0)
        .map(|(_, lane)| *lane)
        .collect()
}

/// Register selectors must list adjacent lanes in order, so only runs like `x`, `xy` or `yzw`
/// have a source form.
fn is_contiguous_lanes(mask: u16) -> bool {
    mask != 0 && {
        let run = mask >> mask.trailing_zeros();
        run & (run + 1) == 0
    }
}

/// Selector made of the first `len` lanes.
fn lane_prefix(len: u16) -> String {
    LANES[..len as usize].iter().collect()
}

fn decode_system(dst: u16, src: u16, extra: u16) -> Option<String> {
    match (dst, extra) {
        (0, 0) if src == 0 => Some("halt".to_owned()),
        (0, 1) if src == 0 => Some("nop".to_owned()),
        (0, 1) => Some(format!("sleep {src}")),
        (1..=3, 1) => {
            let suffix = ["", "l", "h", "w"][dst as usize];
            Some(format!("sleep.{suffix} {}", reg(src)))
        }
        _ => None,
    }
}

fn decode_wselect(dst: u16, src: u16, extra: u16) -> Option<String> {
    let name = ["wmov", "wswap", "wadd", "wsub"][(extra & 3) as usize];
    let lane = LANES[(extra >> 2) as usize];
    Some(format!("{name} {}, {}.{lane}", reg(dst), reg(src)))
}

fn decode_move(dst: u16, src: u16, extra: u16) -> Option<String> {
    let mask = !extra & 0xF;
    if !is_contiguous_lanes(mask) || !is_writable(dst) {
        return None;
    }
    let lanes = lane_mask(mask);
    Some(format!("mov {}.{lanes}, {}.{lanes}", reg(dst), reg(src)))
}

fn decode_swizzle(dst: u16, src: u16, extra: u16) -> Option<String> {
    if !is_writable(dst) {
        return None;
    }
    let bits = (src << 4) | extra;
    let lanes: String = (0..4).map(|lane| LANES[((bits >> (2 * lane)) & 3) as usize]).collect();
    Some(format!("swi {}.{lanes}", reg(dst)))
}

/// Memory operand of a load or store, from the `reg` field and the scatter and increment flags.
fn memory_operand(mem: u16, extra: u16) -> String {
    let scatter = extra & 2 != 0;
    let increment = if extra & 1 != 0 { "+" } else { "" };
    let lanes = if scatter { "xyzw" } else { "x" };
    format!("[{}.{lanes}{increment}]", reg(mem))
}

fn decode_load(dst: u16, mem: u16, extra: u16) -> Option<String> {
    let lanes = lane_prefix(4 - (extra >> 2));
    Some(format!(
        "mov {}.{lanes}, {}",
        reg(dst),
        memory_operand(mem, extra)
    ))
}

fn decode_store(value: u16, mem: u16, extra: u16) -> Option<String> {
    let lanes = lane_prefix(4 - (extra >> 2));
    Some(format!(
        "mov {}, {}.{lanes}",
        memory_operand(mem, extra),
        reg(value)
    ))
}

fn decode_math(dst: u16, src: u16, extra: u16, size: &str) -> Option<String> {
    if !is_writable(dst) {
        return None;
    }
    // With `src == dst` the parser reads `sub dst, dst, dst` as the reverse subtraction, so the
    // forward subtraction has no source form.
    if src == dst && matches!(extra, 0x1 | 0x9) {
        return None;
    }
    let (name, a, b) = match extra {
        0x0 => ("add", dst, src),
        0x1 => ("sub", src, dst),
        0x2 => ("sub", dst, src),
        0x3 => ("eq", dst, src),
        0x4 => ("carry", dst, src),
        0x5 => ("lt", dst, src),
        0x6 => ("gt", dst, src),
        0x7 => ("ne", dst, src),
        0x8 => ("adds", dst, src),
        0x9 => ("subs", src, dst),
        0xA => ("subs", dst, src),
        0xB => ("ge", dst, src),
        0xC => ("ado", dst, src),
        0xD => ("suo", src, dst),
        0xE => ("rso", dst, src),
        0xF => ("le", dst, src),
        _ => return None,
    };
    Some(format!(
        "{name}.{size} {}, {}, {}",
        reg(dst),
        reg(a),
        reg(b)
    ))
}

fn decode_shift(dst: u16, src: u16, extra: u16, size: &str) -> Option<String> {
    if !is_writable(dst) {
        return None;
    }
    let name = match extra & 7 {
        0 => "lsl",
        1 => "lsr",
        2 => "asr",
        3 => "rol",
        7 => "ror",
        _ => return None,
    };
    let amount = if extra & 8 != 0 {
        src.to_string()
    } else {
        reg(src).to_owned()
    };
    Some(format!("{name}.{size} {}, {amount}", reg(dst)))
}

fn decode_bitop(dst: u16, src: u16, extra: u16) -> Option<String> {
    if !is_writable(dst) {
        return None;
    }
    let unary = |name: &str| Some(format!("{name} {}", reg(dst)));
    match (extra, src) {
        (0x6, _) if src == dst => unary("zero"),
        (0x0, 0) => unary("one"),
        (0xF, 0) => unary("all"),
        (0x3, 0) => unary("ndst"),
        (0x0 | 0x3 | 0xF, _) => None,
        _ => {
            let name = match extra {
                0x1 => "nor",
                0x2 => "sand",
                0x4 => "nsad",
                0x5 => "nsrc",
                0x6 => "xor",
                0x7 => "nand",
                0x8 => "and",
                0x9 => "xnor",
                0xA => "swp",
                0xB => "sond",
                0xD => "nsod",
                0xE => "or",
                _ => return None,
            };
            Some(format!("{name} {}, {}", reg(dst), reg(src)))
        }
    }
}

fn decode_specop(dst: u16, src: u16, extra: u16) -> Option<String> {
    let name = match extra {
        0 => "hadd",
        1 => "mul",
        2 => "mlo",
        3 => "mhi",
        4 => "div",
        5 => "rdiv",
        _ => return None,
    };
    Some(format!("{name} {}, {}", reg(dst), reg(src)))
}
