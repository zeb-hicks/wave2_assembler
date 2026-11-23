mod codegen;
mod diag;
mod instruction;
mod lexer;
mod parser;
mod reader;
mod source;

use std::{collections::BTreeMap, ops::Range};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssembledProgram {
    pub memory: Vec<u16>,
    pub code: Vec<u16>,
    pub source_map: BTreeMap<usize, u16>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssemblyDiagnostic {
    pub message: String,
    pub formatted_message: String,
    pub span: Range<usize>,
}

pub fn assemble(source: &str) -> Result<AssembledProgram, String> {
    assemble_with_diagnostics(source).map_err(|diagnostics| {
        diagnostics
            .into_iter()
            .map(|diagnostic| diagnostic.formatted_message)
            .collect::<Vec<_>>()
            .join("\n")
    })
}

pub fn assemble_with_diagnostics(
    source: &str,
) -> Result<AssembledProgram, Vec<AssemblyDiagnostic>> {
    assemble_with_filename(source, "program.w2s")
}

pub fn assemble_with_filename(
    source: &str,
    filename: &str,
) -> Result<AssembledProgram, Vec<AssemblyDiagnostic>> {
    let source_info = source::Source::new_from_string(&source.to_owned(), &filename.to_owned());
    let mut context = diag::Context::new(source_info);
    let mut parser = parser::Parser::new(source, &mut context);

    let mut instructions = Vec::new();
    loop {
        match parser.parse_inst(&mut context) {
            Ok(parsed) => {
                if parsed.is_empty() && parser.at_eof() {
                    break;
                }
                instructions.extend(parsed);
            }
            Err(diagnostic) => {
                let recovery_start = diagnostic.span().low();
                context.add_diag(diagnostic);
                parser.recover_to_next_instruction(recovery_start, &mut context);
            }
        }
    }

    if context.has_errors() {
        return Err(to_assembly_diagnostics(
            context.formatted_diagnostics_with_spans(),
        ));
    }

    let (code, source_spans) =
        codegen::gen_with_source_map(&instructions).map_err(|diagnostics| {
            diagnostics
                .into_iter()
                .map(|diagnostic| AssemblyDiagnostic {
                    message: diagnostic.message().to_owned(),
                    formatted_message: context.format_diagnostic(&diagnostic),
                    span: diagnostic.span().low() as usize..diagnostic.span().high() as usize,
                })
                .collect::<Vec<_>>()
        })?;
    let mut source_map = BTreeMap::new();
    for (offset, address) in source_spans {
        let line = source.as_bytes()[..offset as usize]
            .iter()
            .filter(|&&byte| byte == b'\n')
            .count();
        source_map.entry(line).or_insert(address);
    }

    Ok(AssembledProgram {
        memory: parse_memory_section(source),
        code,
        source_map,
    })
}

fn to_assembly_diagnostics(
    diagnostics: Vec<(String, String, Range<usize>)>,
) -> Vec<AssemblyDiagnostic> {
    diagnostics
        .into_iter()
        .map(|(formatted_message, message, span)| AssemblyDiagnostic {
            message,
            formatted_message,
            span,
        })
        .collect()
}

fn parse_memory_section(source: &str) -> Vec<u16> {
    let mut memory_lines = Vec::new();
    let mut in_memory = false;

    for line in source.lines() {
        let line = line.trim();
        if line.starts_with(".memory") {
            in_memory = true;
        } else if line.starts_with(".code") {
            in_memory = false;
        } else if in_memory {
            memory_lines.push(line);
        }
    }

    let hex_digits = memory_lines
        .iter()
        .filter_map(|line| line.split(';').next())
        .flat_map(str::chars)
        .filter(char::is_ascii_hexdigit);

    let mut words = Vec::new();
    let mut bytes = Vec::new();
    let mut byte = 0u8;
    let mut nibble_count = 0;
    for digit in hex_digits {
        byte = (byte << 4) | digit.to_digit(16).expect("hex digit") as u8;
        nibble_count += 1;
        if nibble_count == 2 {
            bytes.push(byte);
            byte = 0;
            nibble_count = 0;
        }
    }
    words.extend(
        bytes
            .chunks_exact(2)
            .map(|pair| u16::from_be_bytes([pair[0], pair[1]])),
    );
    words
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn maps_code_lines_to_instruction_addresses() {
        let program = assemble(".code\n:start\nnop\njmp :start\nhalt\n").unwrap();

        assert_eq!(program.source_map.get(&1), Some(&0x0040));
        assert_eq!(program.source_map.get(&2), Some(&0x0040));
        assert_eq!(program.source_map.get(&3), Some(&0x0041));
        assert_eq!(program.source_map.get(&4), Some(&0x0043));
    }

    #[test]
    fn assembles_memory_words() {
        let program = assemble(".memory\n000f ff00\n.code\nnop\n").unwrap();

        assert_eq!(program.memory, vec![0x000f, 0xff00]);
    }

    #[test]
    fn reports_errors_after_invalid_characters() {
        let diagnostics = assemble_with_diagnostics("@\nnot_an_instruction\n").unwrap_err();

        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].span, 0..1);
        assert_eq!(
            diagnostics[1].message,
            "invalid instruction `not_an_instruction`"
        );
    }

    #[test]
    fn formats_diagnostics_with_the_requested_filename() {
        let diagnostics = assemble_with_filename("@", "example.w2s").unwrap_err();

        assert!(diagnostics[0].formatted_message.contains("example.w2s"));
    }

    #[test]
    fn recovers_to_later_instructions_on_the_same_line() {
        let diagnostics = assemble_with_diagnostics(".code\nbogus nop bogus\n").unwrap_err();

        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].message, "invalid instruction `bogus`");
        assert_eq!(diagnostics[1].message, "invalid instruction `bogus`");
    }

    #[test]
    fn reports_each_undefined_label_at_its_reference() {
        let source = ".code\njmp :missing1\njmp :missing2\n";
        let diagnostics = assemble_with_diagnostics(source).unwrap_err();
        let first = source.find(":missing1").unwrap();
        let second = source.find(":missing2").unwrap();

        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].span, first..first + ":missing1".len());
        assert_eq!(diagnostics[1].span, second..second + ":missing2".len());
    }

    #[test]
    fn reports_duplicate_and_undefined_labels_together() {
        let diagnostics =
            assemble_with_diagnostics(".code\n:loop\nnop\n:loop\njmp :missing\n").unwrap_err();

        assert_eq!(diagnostics.len(), 2);
        assert!(diagnostics[0].message.starts_with("Duplicate label: "));
        assert!(diagnostics[1].message.starts_with("Undefined label: "));
    }

    #[test]
    fn invalid_section_diagnostic_points_to_the_section_name() {
        let diagnostics = assemble_with_diagnostics(".bogus\n").unwrap_err();

        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].span, 1..6);
    }

    #[test]
    fn move_selector_mismatch_highlights_both_operands() {
        for (source, expected) in [
            ("mov r0.xy, r1.xyz", "r0.xy, r1.xyz"),
            ("mov r0.xy, r1.xyz\n", "r0.xy, r1.xyz"),
            ("mov r0, r1.x nop", "r0, r1.x"),
        ] {
            let diagnostics = assemble_with_diagnostics(source).unwrap_err();
            let diagnostic = diagnostics
                .iter()
                .find(|diagnostic| {
                    diagnostic.message == "lhs and rhs of move must select the same elements"
                })
                .unwrap();
            assert_eq!(&source[diagnostic.span.clone()], expected);
        }

        assert!(assemble("mov r0.xy, r1.xy").is_ok());
    }

    #[test]
    fn memory_to_memory_move_highlights_both_operands() {
        for source in ["mov [r0.x], [r1.xyzw+]", "mov [r0.x], [r1.xyzw+] nop"] {
            let diagnostics = assemble_with_diagnostics(source).unwrap_err();
            let diagnostic = diagnostics
                .iter()
                .find(|diagnostic| {
                    diagnostic.message == "cannot move between two pointers directly"
                })
                .unwrap();
            assert_eq!(&source[diagnostic.span.clone()], "[r0.x], [r1.xyzw+]");
        }
    }

    #[test]
    fn memory_operand_spans_exclude_following_tokens() {
        for (source, expected) in [
            ("mov [r0.x+], r1.x", "[r0.x+]"),
            ("mov r0.x, [r1.x] nop", "[r1.x]"),
            ("mov r0.x, [r1.x", "[r1.x"),
            ("mov r0.x, [r1.x+ nop", "[r1.x+"),
        ] {
            let source_info =
                source::Source::new_from_string(&source.to_owned(), &"test.w2s".to_owned());
            let mut context = diag::Context::new(source_info);
            let mut parser = parser::Parser::new(source, &mut context);
            let instructions = parser.parse_inst(&mut context).unwrap();
            let mem = match instructions[0].kind() {
                instruction::InstructionKind::Load { mem, .. }
                | instruction::InstructionKind::Store { mem, .. } => mem,
                other => panic!("expected load or store, got {other:?}"),
            };
            let span = mem.span();
            assert_eq!(&source[span.low() as usize..span.high() as usize], expected);
        }
    }
}
