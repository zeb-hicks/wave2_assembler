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
            .find(|diagnostic| diagnostic.message == "cannot move between two pointers directly")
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

fn program(memory: Vec<u16>, code: Vec<u16>) -> AssembledProgram {
    AssembledProgram {
        memory,
        code,
        banks: Default::default(),
        source_map: Default::default(),
    }
}

#[test]
fn binary_v1_layout() {
    let bin = build_binary(
        BinaryVersion::V1,
        &program(vec![0x000f], vec![0x1234, 0x5678]),
    )
    .unwrap();
    assert_eq!(bin, b"MWvm\x01\x07\x09\x00\x0f\x12\x34\x56\x78");

    let bin = build_binary(BinaryVersion::V1, &program(vec![], vec![0x1234])).unwrap();
    assert_eq!(bin, b"MWvm\x01\x07\x07\x12\x34");
}

#[test]
fn binary_v1_rejects_oversized_memory() {
    let err = build_binary(BinaryVersion::V1, &program(vec![0; 125], vec![])).unwrap_err();
    assert!(matches!(err, BinaryError::TooLarge { .. }));
    assert!(build_binary(BinaryVersion::V1, &program(vec![0; 124], vec![])).is_ok());
}

#[test]
fn binary_v2_layout() {
    let bin = build_binary(
        BinaryVersion::V2,
        &program(vec![0x000f], vec![0x1234, 0x5678]),
    )
    .unwrap();
    assert_eq!(
        bin,
        b"MWvm\x02\x01\x00\x00\x00\x02\x00\x0f\x02\x00\x00\x00\x04\x12\x34\x56\x78"
    );

    let bin = build_binary(BinaryVersion::V2, &program(vec![0; 300], vec![])).unwrap();
    assert_eq!(&bin[..10], b"MWvm\x02\x01\x00\x00\x02\x58");
}

#[test]
fn binary_version_parsing() {
    assert_eq!("v1".parse(), Ok(BinaryVersion::V1));
    assert_eq!("2".parse(), Ok(BinaryVersion::V2));
    assert!("v3".parse::<BinaryVersion>().is_err());
    assert_eq!(BinaryVersion::default(), BinaryVersion::LATEST);
}

#[test]
fn bank_sections_place_code_in_banks() {
    let program = assemble(".memory\n000f\n.bank 2\n:a\nnop\njmp :a\n.code\nhalt\n").unwrap();

    assert_eq!(program.memory, vec![0x000f]);
    assert_eq!(program.code, vec![0x0000]);
    assert_eq!(program.banks.len(), 1);
    assert_eq!(program.banks[&0x12], vec![0x0010, 0xffd6, 0x0100]);
}

#[test]
fn jumps_across_banks_go_through_trampolines() {
    let program =
        assemble(".code\njmp :far\n:near\nhalt\n.bank 1\n:far\njmp :near\njmp :far\n").unwrap();

    assert_eq!(
        program.code,
        [
            0xff16, 0x0046, 0x0000, 0x0011, 0x0100, 0x0000, 0xefd7, 0x0000, 0xefd6, 0x0310, 0xfe07,
            0xefd6, 0x0047, 0xeec6, 0xf575,
        ]
    );
    assert_eq!(program.banks[&0x11], vec![0xffd6, 0x0045, 0xffd6, 0x0100]);
}

#[test]
fn bank_jumps_inline_their_entries_and_share_one_trampoline() {
    let program = assemble(
        ".code\njmp :far\njmp :far\njmp :other\n.bank 1\n:far\nhalt\n.bank 255\nnop\n:other\nhalt\n",
    )
    .unwrap();

    assert_eq!(program.code.len(), 3 * 5 + 9);
    assert_eq!(&program.code[..5], &[0xff16, 0x004f, 0, 0x11, 0x100]);
    assert_eq!(&program.code[5..10], &[0xff16, 0x004f, 0, 0x11, 0x100]);
    assert_eq!(&program.code[10..15], &[0xff16, 0x004f, 0, 0x10f, 0x101]);
}

#[test]
fn conditional_bank_jumps_branch_over_inline_entries() {
    let program =
        assemble(".code\njeq r0, :far\njne r1, :far\nhalt\n.bank 1\n:far\nhalt\n").unwrap();

    assert_eq!(program.code.len(), 25 + 9);
    assert_eq!(program.code[2], 0x0f96);
    assert_eq!(
        &program.code[3..12],
        &[0xffd6, 0x47, 0xffd6, 0x4c, 0xff16, 0x59, 0, 0x11, 0x100]
    );
    assert_eq!(program.code[14], 0x0f96);
    assert_eq!(
        &program.code[15..24],
        &[0xffd6, 0x53, 0xffd6, 0x58, 0xff16, 0x59, 0, 0x11, 0x100]
    );
    assert_eq!(program.source_map.get(&1), Some(&0x0040));
    assert_eq!(program.source_map.get(&2), Some(&0x004c));
    assert_eq!(program.source_map.get(&3), Some(&0x0058));
}

#[test]
fn shared_trampoline_capacity_includes_inline_entries() {
    for (jumps, banks, available_nops) in [
        ("jmp :a\n", ".bank 1\n:a\nhalt\n", 178),
        ("jeq r0, :a\n", ".bank 1\n:a\nhalt\n", 171),
        (
            "jmp :a\njmp :b\n",
            ".bank 1\n:a\nhalt\n.bank 2\n:b\nhalt\n",
            173,
        ),
    ] {
        let source = |n| format!(".code\n{}{jumps}{banks}", "nop\n".repeat(n));
        assert_eq!(assemble(&source(available_nops)).unwrap().code.len(), 192);
        let diagnostics = assemble_with_diagnostics(&source(available_nops + 1)).unwrap_err();
        assert!(diagnostics
            .iter()
            .any(|d| d.message.contains("no room left in private memory")));
    }
}

#[test]
fn bank_jump_growth_updates_bank_labels_and_capacity() {
    let program = assemble(
        ".code\njmp :start\n.bank 1\n:start\njmp :other\n:after\njmp :after\n.bank 2\n:other\njmp :after\n",
    )
    .unwrap();
    assert_eq!(
        program.banks[&0x11],
        [0xff16, 0x45, 0, 0x12, 0x100, 0xffd6, 0x105]
    );
    assert_eq!(program.banks[&0x12], [0xff16, 0x45, 0, 0x11, 0x105]);

    let source = |n| {
        format!(
            ".bank 1\n{}jmp :other\n.bank 2\n:other\nhalt\n",
            "nop\n".repeat(n)
        )
    };
    assert_eq!(assemble(&source(507)).unwrap().banks[&0x11].len(), 512);
    assert!(assemble_with_diagnostics(&source(508))
        .unwrap_err()
        .iter()
        .any(|d| d.message.contains("bank code is 513 words")));
    let conditional = |n| {
        format!(
            ".bank 1\n{}jne r0, :other\n.bank 2\n:other\nhalt\n",
            "nop\n".repeat(n)
        )
    };
    assert_eq!(assemble(&conditional(500)).unwrap().banks[&0x11].len(), 512);
    assert!(assemble_with_diagnostics(&conditional(501))
        .unwrap_err()
        .iter()
        .any(|d| d.message.contains("bank code is 513 words")));
}

#[test]
fn expanded_jumps_relocate_literals_and_repeated_sections() {
    let program = assemble(
        ".code\njmp :first\n:local\nset r0, :local\n.bank 1\n:first\njmp :second\n.bank 2\n:second\nhalt\n.bank 1\nset r1, :later\n:later\njmp :local\n",
    )
    .unwrap();
    assert_eq!(
        &program.code[..7],
        &[0xff16, 0x47, 0, 0x11, 0x100, 0x8fd6, 0x45]
    );
    assert_eq!(
        program.banks[&0x11],
        [0xff16, 0x47, 0, 0x12, 0x100, 0x9fd6, 0x107, 0xffd6, 0x45]
    );
}

#[test]
fn numeric_and_same_bank_conditional_jumps_remain_direct() {
    let program = assemble(".code\njeq r0, :local\njne r1, $1234\n:local\nhalt\n").unwrap();
    assert_eq!(program.code.len(), 11);
    assert_eq!(&program.code[2..5], &[0x0f96, 0xffd6, 0x4a]);
    assert_eq!(&program.code[7..10], &[0x0f96, 0xffd6, 0x1234]);
}

#[test]
fn direct_jumps_do_not_create_trampolines() {
    let program =
        assemble(".code\n:private\njmp :private\n.bank 1\n:local\njmp :local\njmp :private\n")
            .unwrap();
    assert_eq!(program.code, [0xffd6, 0x0040]);
    assert_eq!(program.banks[&0x11], [0xffd6, 0x0100, 0xffd6, 0x0040]);
}

#[test]
fn label_literals_cannot_cross_banks() {
    let diagnostics =
        assemble_with_diagnostics(".bank 1\n:far\nhalt\n.code\nset r0, :far\n").unwrap_err();

    assert_eq!(diagnostics.len(), 1);
    assert!(diagnostics[0].message.contains("different bank"));
}

#[test]
fn rejects_out_of_range_bank_and_overlong_private_code() {
    assert!(assemble_with_diagnostics(".bank 256\nnop\n").is_err());
    assert!(assemble_with_diagnostics(".page 1\nnop\n").is_err());

    let nops = "nop\n".repeat(0xc1);
    assert!(assemble_with_diagnostics(&format!(".code\n{nops}.bank 0\nnop\n")).is_err());
    assert!(assemble_with_diagnostics(&format!(".code\n{nops}")).is_ok());
}

#[test]
fn binary_banks() {
    let mut program = program(vec![], vec![0x1234]);
    program.banks.insert(0x12, vec![0xabcd]);

    assert_eq!(
        build_binary(BinaryVersion::V2, &program).unwrap(),
        b"MWvm\x02\x02\x00\x00\x00\x02\x12\x34\x03\x00\x00\x00\x04\x00\x12\xab\xcd"
    );
    assert_eq!(
        build_binary(BinaryVersion::V1, &program),
        Err(BinaryError::BanksUnsupported {
            version: BinaryVersion::V1
        })
    );
}

#[test]
fn every_decodable_word_reassembles_to_itself() {
    let words: Vec<u16> = (0..=u16::MAX)
        .filter(|&word| decode_word(word).is_some())
        .collect();
    let lines: Vec<String> = words
        .iter()
        .map(|&word| decode_word(word).unwrap())
        .collect();
    let program = assemble(&format!(".code\n{}\n", lines.join("\n"))).unwrap();

    let mismatches: Vec<(String, u16, u16)> = lines
        .iter()
        .zip(words.iter().zip(&program.code))
        .filter(|(_, (word, emitted))| word != emitted)
        .map(|(line, (word, emitted))| (line.clone(), *word, *emitted))
        .take(10)
        .collect();
    assert!(mismatches.is_empty(), "mismatches: {mismatches:04x?}");
    assert_eq!(program.code.len(), words.len());
}

#[test]
fn jmp_idiom_disassembles_with_its_offset_word() {
    let words = [0xFFD6, 0x0042, 0x0000];
    let lines = disassemble(&words);

    assert_eq!(lines, vec!["jmp $0042", "halt"]);
    assert_eq!(assemble(&lines.join("\n")).unwrap().code, words);
}

#[test]
fn decompiled_source_reassembles_to_the_same_program() {
    let program = assemble(
        ".memory\n000f ff00\n.code\nnop\nmov r0.xy, r1.xy\nswi r2.yxzw\nsleep 3\n.bank 2\nadd.b r0, r0, r1\nhalt\n",
    )
    .unwrap();

    let again = assemble(&decompile(&program)).unwrap();

    assert_eq!(again.memory, program.memory);
    assert_eq!(again.code, program.code);
    assert_eq!(again.banks, program.banks);
}

#[test]
fn parse_binary_inverts_build_binary() {
    let flat = assemble(".memory\n000f ff00\n.code\nnop\nhalt\n").unwrap();
    let parsed = parse_binary(&build_binary(BinaryVersion::V1, &flat).unwrap()).unwrap();
    assert_eq!(parsed.memory, flat.memory);
    assert_eq!(parsed.code, flat.code);

    let banked = assemble(".code\nnop\n.bank 3\nhalt\n").unwrap();
    let parsed = parse_binary(&build_binary(BinaryVersion::V2, &banked).unwrap()).unwrap();
    assert_eq!(parsed.code, banked.code);
    assert_eq!(parsed.banks, banked.banks);
}

#[test]
fn parse_hex_words_ignores_whitespace_and_comments() {
    assert_eq!(
        parse_hex_words("0fd6 ; comment with ce\n0000\n").unwrap(),
        vec![0x0fd6, 0x0000]
    );
    assert!(parse_hex_words("000").is_err());
    assert!(parse_hex_words("zzzz").is_err());
}
