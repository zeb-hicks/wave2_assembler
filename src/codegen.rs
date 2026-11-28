use std::collections::{BTreeMap, HashMap};

use crate::{
    diag::Diagnostic,
    instruction::{Instruction, InstructionKind, OpSize, RegSelector, ShiftAmount},
    lexer::Span,
};

/// Words available to private code (and trampolines) between 0x0040 and 0x00ff.
const PRIVATE_START: u16 = 0x0040;
const PRIVATE_END: u16 = 0x0100;
/// Start of the banked memory aperture, which every bank's code is placed at.
const BANK_START: u16 = 0x0100;
const BANK_WORDS: usize = 0x200;
/// The bank id selected by bank `n` is `FIRST_BANK_ID + n`.
pub const FIRST_BANK_ID: u16 = 0x10;
/// Address of the vector containing both CBK mirrors in its y and z words.
const CBK_VECTOR_ADDRESS: u16 = 0x0310;

/// `r6.x` holds the address of the CBK vector and is saved and restored by the trampoline.
const TRAMPOLINE_PTR: u8 = 0xe;
const TRAMPOLINE_LEN: usize = 9;

/// `None` is the private memory region, `Some(n)` is bank `n`.
type Bank = Option<u8>;

pub struct Generated {
    pub code: Vec<u16>,
    pub banks: BTreeMap<u16, Vec<u16>>,
    pub source_map: Vec<(u32, u16)>,
}

pub fn gen_with_source_map(insts: &[Instruction]) -> Result<Generated, Vec<Diagnostic>> {
    let mut banks: BTreeMap<Bank, Vec<GI>> = BTreeMap::new();
    let mut bank_spans: HashMap<Bank, Span> = HashMap::new();
    let mut current: Bank = None;
    let mut source_map = Vec::new();
    let mut diagnostics = Vec::new();

    let mut labels: HashMap<u64, (Bank, u16)> = HashMap::new();
    let mut label_banks = HashMap::new();
    for inst in insts {
        match *inst.kind() {
            InstructionKind::Section { bank } => current = bank,
            InstructionKind::LabelDefinition { label } => {
                label_banks.entry(label).or_insert(current);
            }
            _ => {}
        }
    }
    current = None;
    let mut lengths: BTreeMap<Bank, usize> = BTreeMap::new();
    let mut bank_jump_span = None;

    for inst in insts.iter() {
        let span = inst.span();
        if let InstructionKind::Section { bank } = *inst.kind() {
            current = bank;
            bank_spans.entry(bank).or_insert(span);
            continue;
        }

        let words = banks.entry(current).or_default();
        let base = match current {
            None => PRIVATE_START,
            Some(_) => BANK_START,
        };
        let len = lengths.entry(current).or_default();
        source_map.push((span.low(), base.wrapping_add(*len as u16)));

        for gi in gen_inst(inst.clone()) {
            if let GI::LabelDefinition(label) = gi {
                if labels.contains_key(&label) {
                    diagnostics.push(Diagnostic::new(format!("Duplicate label: {}", label), span));
                } else {
                    labels.insert(label, (current, base.wrapping_add(*len as u16)));
                }
            } else {
                let size = match gi {
                    GI::JumpToLabel(label, target_span, conditional) => {
                        let cross_bank = matches!(
                            label_banks.get(&label),
                            Some(Some(target)) if Some(*target) != current
                        );
                        if cross_bank {
                            bank_jump_span.get_or_insert(target_span);
                            source_map.push((
                                target_span.low(),
                                base.wrapping_add((*len + if conditional { 9 } else { 4 }) as u16),
                            ));
                            if conditional {
                                10
                            } else {
                                5
                            }
                        } else if conditional {
                            source_map
                                .push((target_span.low(), base.wrapping_add((*len + 2) as u16)));
                            3
                        } else {
                            source_map
                                .push((target_span.low(), base.wrapping_add((*len + 1) as u16)));
                            2
                        }
                    }
                    _ => 1,
                };
                *len += size;
                words.push(gi);
            }
        }
    }

    let uses_banks = banks.keys().any(Option::is_some);
    let private_len = lengths.get(&None).copied().unwrap_or(0);
    if uses_banks && PRIVATE_START as usize + private_len > PRIVATE_END as usize {
        diagnostics.push(Diagnostic::new(
            String::from("private code does not fit below the banked memory aperture (0x0100)"),
            bank_spans.get(&None).copied().unwrap_or(Span::DUMMY),
        ));
    }
    for (bank, len) in &lengths {
        if bank.is_some() && *len > BANK_WORDS {
            diagnostics.push(Diagnostic::new(
                format!("bank code is {} words, but a bank holds {BANK_WORDS}", len),
                bank_spans.get(bank).copied().unwrap_or(Span::DUMMY),
            ));
        }
    }

    let trampoline_base = PRIVATE_START.wrapping_add(private_len as u16);
    if let Some(span) = bank_jump_span {
        if PRIVATE_START as usize + private_len + TRAMPOLINE_LEN > PRIVATE_END as usize {
            diagnostics.push(Diagnostic::new(
                String::from("no room left in private memory for the bank jump trampoline"),
                span,
            ));
        }
    }

    let mut resolved: BTreeMap<Bank, Vec<u16>> = BTreeMap::new();
    for (bank, words) in &banks {
        let out = resolved.entry(*bank).or_default();
        for gi in words {
            match gi {
                GI::Instruction(inst) => out.push(*inst),
                GI::JumpToLabel(label, span, conditional) => match labels.get(label) {
                    Some(&(target_bank, addr)) => match target_bank {
                        Some(target) if target_bank != *bank => {
                            if *conditional {
                                // The original conditional skips two words, so use two short
                                // jumps to select the inline entry or the following instruction.
                                let base = if bank.is_some() {
                                    BANK_START
                                } else {
                                    PRIVATE_START
                                };
                                let entry = base.wrapping_add((out.len() + 5) as u16);
                                let after = base.wrapping_add((out.len() + 10) as u16);
                                out.extend([0x0f96, 0xffd6, entry, 0xffd6, after]);
                            }
                            out.extend([
                                op_from_parts(0xf, 0xf, 0x1, opcode::LOAD),
                                trampoline_base,
                                0,
                                FIRST_BANK_ID + u16::from(target),
                                addr,
                            ]);
                        }
                        _ => {
                            if *conditional {
                                out.push(0x0f96);
                            }
                            out.extend([0xffd6, addr]);
                        }
                    },
                    None => {
                        diagnostics.push(Diagnostic::new(
                            format!("Undefined label: {}", label),
                            *span,
                        ));
                    }
                },
                GI::LabelLiteral(label, span) => match labels.get(label) {
                    Some(&(target_bank, addr)) => {
                        if target_bank.is_some() && target_bank != *bank {
                            diagnostics.push(Diagnostic::new(
                                String::from(
                                    "label lives in a different bank, its address can only be used as a jump target",
                                ),
                                *span,
                            ));
                        }
                        out.push(addr);
                    }
                    None => {
                        diagnostics.push(Diagnostic::new(
                            format!("Undefined label: {}", label),
                            *span,
                        ));
                        out.push(0);
                    }
                },
                GI::LabelDefinition(_) => {}
            }
        }
    }

    if !diagnostics.is_empty() {
        return Err(diagnostics);
    }

    let mut code = resolved.remove(&None).unwrap_or_default();
    if bank_jump_span.is_some() {
        code.extend(trampoline(trampoline_base));
    }
    let banks = resolved
        .into_iter()
        .filter_map(|(bank, words)| Some((FIRST_BANK_ID + u16::from(bank?), words)))
        .filter(|(_, words)| !words.is_empty())
        .collect();

    Ok(Generated {
        code,
        banks,
        source_map,
    })
}

/// Switches banks and jumps using `ri = [pc, 0, bank, target]`, preserving `r6`.
/// The saved pointer occupies writable private code, so this routine is not reentrant.
fn trampoline(base: u16) -> [u16; TRAMPOLINE_LEN] {
    let ptr = TRAMPOLINE_PTR;
    let ri = 0xf;
    let load_inline = |reg| op_from_parts(reg, ri, 0xd, opcode::LOAD);
    let store_inline = |reg| op_from_parts(reg, ri, 0xd, opcode::STORE);

    let save_ptr = base + 1;
    [
        store_inline(ptr),
        0,
        load_inline(ptr),
        CBK_VECTOR_ADDRESS,
        // The VM writes y before z, leaving the second CBK mirror's bank selected.
        op_from_parts(ri, ptr, 0, opcode::STORE),
        load_inline(ptr),
        save_ptr,
        op_from_parts(ptr, ptr, 0xc, opcode::LOAD),
        op_from_parts(ri, 0x5, 0x7, opcode::SWIZZLE),
    ]
}

#[derive(Debug, Clone)]
pub enum GI {
    Instruction(u16),
    LabelDefinition(u64),
    LabelLiteral(u64, Span),
    JumpToLabel(u64, Span, bool),
}

fn gen_inst(inst: Instruction) -> Vec<GI> {
    use InstructionKind::*;
    let span = inst.span();
    match *inst.kind() {
        Section { .. } => vec![],
        LabelDefinition { label } => {
            vec![GI::LabelDefinition(label)]
        }
        LabelJump {
            label,
            conditional,
            target_span,
        } => {
            vec![GI::JumpToLabel(label, target_span, conditional)]
        }
        LabelLiteral { label } => {
            vec![GI::LabelLiteral(label, span)]
        }
        Nop => {
            vec![GI::Instruction(op_from_parts(0, 0, 1, opcode::SYSTEM))]
        }
        Halt => {
            vec![GI::Instruction(op_from_parts(0, 0, 0, opcode::SYSTEM))]
        }
        Sleep { ticks } => {
            vec![GI::Instruction(op_from_parts(0, ticks, 1, opcode::SYSTEM))]
        }
        Sleep8L { src } => {
            vec![GI::Instruction(op_from_parts(
                1,
                src.idx(),
                1,
                opcode::SYSTEM,
            ))]
        }
        Sleep8H { src } => {
            vec![GI::Instruction(op_from_parts(
                2,
                src.idx(),
                1,
                opcode::SYSTEM,
            ))]
        }
        Sleep16 { src } => {
            vec![GI::Instruction(op_from_parts(
                3,
                src.idx(),
                1,
                opcode::SYSTEM,
            ))]
        }
        Move { src, dst } => {
            // place a 1 bit everywhere we want to *not* move
            let skip_mask = src.selector().bits() ^ 0b1111;
            vec![GI::Instruction(op_from_parts(
                dst.reg().idx(),
                src.reg().idx(),
                skip_mask,
                opcode::MOVE,
            ))]
        }
        Swizzle { reg } => {
            let bits = reg.selector().bits();
            let source = bits >> 4;
            let extra = bits & 0b1111;
            vec![GI::Instruction(op_from_parts(
                reg.reg().idx(),
                source,
                extra,
                opcode::SWIZZLE,
            ))]
        }
        Load { mem, dst } => {
            let size = 4 - dst.selector().bits().count_ones() as u8;
            let scatter = u8::from(mem.scatter());
            let increment = u8::from(mem.increment());
            let extra = (size << 2) | (scatter << 1) | increment;
            vec![GI::Instruction(op_from_parts(
                dst.reg().idx(),
                mem.reg().idx(),
                extra,
                opcode::LOAD,
            ))]
        }
        Store { src, mem } => {
            let size = 4 - src.selector().bits().count_ones() as u8;
            let scatter = u8::from(mem.scatter());
            let increment = u8::from(mem.increment());
            let extra = (size << 2) | (scatter << 1) | increment;
            // this uses src as the dest operand and mem as the source operand because
            // both load and store use the source as an address and dest as a value
            // https://github.com/Meisaka/MeiVM2/blob/cd687f44a11bc3a0f318dcb1badb23f1f8dce44f/vm.txt#L64-L65
            vec![GI::Instruction(op_from_parts(
                src.reg().idx(),
                mem.reg().idx(),
                extra,
                opcode::STORE,
            ))]
        }
        WAdd { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.reg().idx(),
            wselect_ops::WADD | src.selector().bits() << 2,
            opcode::WSELECT,
        ))],
        WSub { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.reg().idx(),
            wselect_ops::WSUB | src.selector().bits() << 2,
            opcode::WSELECT,
        ))],
        WSwap { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.reg().idx(),
            wselect_ops::WSWAP | src.selector().bits() << 2,
            opcode::WSELECT,
        ))],
        WMove { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.reg().idx(),
            wselect_ops::WMOVE | src.selector().bits() << 2,
            opcode::WSELECT,
        ))],
        Add { size, src, dst } => vec![GI::Instruction(math_op(math_ops::ADD, size, src, dst))],
        Sub { size, src, dst } => vec![GI::Instruction(math_op(math_ops::SUB, size, src, dst))],
        RSub { size, src, dst } => vec![GI::Instruction(math_op(math_ops::RSUB, size, src, dst))],
        Eq { size, src, dst } => vec![GI::Instruction(math_op(math_ops::EQ, size, src, dst))],
        Carry { size, src, dst } => vec![GI::Instruction(math_op(math_ops::CARRY, size, src, dst))],
        LessU { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::LESS_U, size, src, dst))]
        }
        GreaterU { size, src, dst } => vec![GI::Instruction(math_op(
            math_ops::GREATER_U,
            size,
            src,
            dst,
        ))],
        NotEq { size, src, dst } => vec![GI::Instruction(math_op(math_ops::NOTEQ, size, src, dst))],
        AddSaturate { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::ADD_SAT, size, src, dst))]
        }
        SubSaturate { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::SUB_SAT, size, src, dst))]
        }
        SubRevSaturate { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::RSUB_SAT, size, src, dst))]
        }
        GreaterEqU { size, src, dst } => vec![GI::Instruction(math_op(
            math_ops::GREATER_EQ_U,
            size,
            src,
            dst,
        ))],
        AddOver { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::ADD_OVER, size, src, dst))]
        }
        SubOver { size, src, dst } => {
            vec![GI::Instruction(math_op(math_ops::SUB_OVER, size, src, dst))]
        }
        RSubOver { size, src, dst } => vec![GI::Instruction(math_op(
            math_ops::RSUB_OVER,
            size,
            src,
            dst,
        ))],
        LessEqU { size, src, dst } => vec![GI::Instruction(math_op(
            math_ops::LESS_EQ_U,
            size,
            src,
            dst,
        ))],
        HorizontalAdd { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::HORIZONTAL_ADD,
            opcode::SPECOP,
        ))],
        MultiplySaturate { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::MULTIPLY_SAT,
            opcode::SPECOP,
        ))],
        MultiplyLow { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::MULTIPLY_LOW,
            opcode::SPECOP,
        ))],
        MultiplyHigh { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::MULTIPLY_HIGH,
            opcode::SPECOP,
        ))],
        Divide { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::DIVIDE,
            opcode::SPECOP,
        ))],
        ReciprocalDivide { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            spec_ops::RECIPROCAL_DIVIDE,
            opcode::SPECOP,
        ))],
        ShiftLeft { size, dst, amount } => vec![GI::Instruction(shift_op(
            shift_ops::LEFT_SHIFT,
            size,
            dst,
            amount,
        ))],
        ShiftRightLogical { size, dst, amount } => {
            vec![GI::Instruction(shift_op(
                shift_ops::LOGICAL_RIGHT_SHIFT,
                size,
                dst,
                amount,
            ))]
        }
        ShiftRightArithmetic { size, dst, amount } => {
            vec![GI::Instruction(shift_op(
                shift_ops::ARITHMETIC_RIGHT_SHIFT,
                size,
                dst,
                amount,
            ))]
        }
        RotateLeft { size, dst, amount } => {
            vec![GI::Instruction(shift_op(
                shift_ops::ROTATE_LEFT,
                size,
                dst,
                amount,
            ))]
        }
        RotateRight { size, dst, amount } => {
            vec![GI::Instruction(shift_op(
                shift_ops::ROTATE_RIGHT,
                size,
                dst,
                amount,
            ))]
        }
        And { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::AND,
            opcode::BITOP,
        ))],
        Or { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::OR,
            opcode::BITOP,
        ))],
        Xor { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::XOR,
            opcode::BITOP,
        ))],
        Nand { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::NAND,
            opcode::BITOP,
        ))],
        Nor { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::NOR,
            opcode::BITOP,
        ))],
        XNor { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::XNOR,
            opcode::BITOP,
        ))],
        NotDst { dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            0,
            bit_ops::NOT_DST,
            opcode::BITOP,
        ))],
        NotSrc { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::NOT_SRC,
            opcode::BITOP,
        ))],
        SrcAndNotDst { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::SRC_AND_NOT_DST,
            opcode::BITOP,
        ))],
        NotSrcAndDst { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::NOT_SRC_AND_DST,
            opcode::BITOP,
        ))],
        SrcOrNotDst { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::SRC_OR_NOT_DST,
            opcode::BITOP,
        ))],
        NotSrcOrDst { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::NOT_SRC_OR_DST,
            opcode::BITOP,
        ))],
        All { dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            0,
            bit_ops::ALL,
            opcode::BITOP,
        ))],
        Zero { dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            dst.idx(),
            bit_ops::XOR,
            opcode::BITOP,
        ))],
        One { dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            0,
            bit_ops::ONE,
            opcode::BITOP,
        ))],
        Swap { src, dst } => vec![GI::Instruction(op_from_parts(
            dst.idx(),
            src.idx(),
            bit_ops::SWAP,
            opcode::BITOP,
        ))],
        Raw { val } => vec![GI::Instruction(val)],
    }
}

fn op_from_parts(dst: u8, src: u8, extra: u8, op: u8) -> u16 {
    (u16::from(dst) << 12) | (u16::from(src) << 8) | (u16::from(extra) << 4) | u16::from(op)
}

fn math_op(op: u8, size: OpSize, src: RegSelector, dst: RegSelector) -> u16 {
    let size = match size {
        OpSize::Byte => opcode::MATH8,
        OpSize::Word => opcode::MATH16,
    };
    op_from_parts(dst.idx(), src.idx(), op, size)
}

fn shift_op(op: u8, size: OpSize, dst: RegSelector, amount: ShiftAmount) -> u16 {
    let size = match size {
        OpSize::Byte => opcode::SHIFT8,
        OpSize::Word => opcode::SHIFT16,
    };
    let (op, src) = match amount {
        ShiftAmount::Register(reg) => (op, reg.idx()),
        ShiftAmount::Const(val, _) => (op | 0b1000, val),
    };
    op_from_parts(dst.idx(), src, op, size)
}

mod opcode {
    /// TODO: implement
    pub(super) const SYSTEM: u8 = 0b0000;
    pub(super) const WSELECT: u8 = 0b0001;
    #[expect(dead_code, reason = "not yet used by the VM")]
    pub(super) const EXTRA2: u8 = 0b0010;
    #[expect(dead_code, reason = "not yet used by the VM")]
    pub(super) const EXTRA3: u8 = 0b0011;
    pub(super) const MOVE: u8 = 0b0100;
    pub(super) const SWIZZLE: u8 = 0b0101;
    pub(super) const LOAD: u8 = 0b0110;
    pub(super) const STORE: u8 = 0b0111;
    pub(super) const MATH8: u8 = 0b1000;
    pub(super) const MATH16: u8 = 0b1001;
    pub(super) const SHIFT8: u8 = 0b1010;
    pub(super) const SHIFT16: u8 = 0b1011;
    pub(super) const BITOP: u8 = 0b1100;
    pub(super) const SPECOP: u8 = 0b1101;
    /// TODO: implement
    #[expect(dead_code, reason = "not yet used by the VM")]
    pub(super) const EXTRA14: u8 = 0b1110;
    #[expect(dead_code, reason = "not yet used by the VM")]
    pub(super) const EXTRA15: u8 = 0b1111;
}

mod wselect_ops {
    pub(super) const WMOVE: u8 = 0b0000;
    pub(super) const WSWAP: u8 = 0b0001;
    pub(super) const WADD: u8 = 0b0010;
    pub(super) const WSUB: u8 = 0b0011;
}

mod math_ops {
    pub(super) const ADD: u8 = 0x0;
    pub(super) const SUB: u8 = 0x1;
    pub(super) const RSUB: u8 = 0x2;
    pub(super) const EQ: u8 = 0x3;
    pub(super) const CARRY: u8 = 0x4;
    pub(super) const LESS_U: u8 = 0x5;
    pub(super) const GREATER_U: u8 = 0x6;
    pub(super) const NOTEQ: u8 = 0x7;
    pub(super) const ADD_SAT: u8 = 0x8;
    pub(super) const SUB_SAT: u8 = 0x9;
    pub(super) const RSUB_SAT: u8 = 0xA;
    pub(super) const GREATER_EQ_U: u8 = 0xB;
    pub(super) const ADD_OVER: u8 = 0xC;
    pub(super) const SUB_OVER: u8 = 0xD;
    pub(super) const RSUB_OVER: u8 = 0xE;
    pub(super) const LESS_EQ_U: u8 = 0xF;
}

mod shift_ops {
    pub(super) const LEFT_SHIFT: u8 = 0b0000;
    pub(super) const LOGICAL_RIGHT_SHIFT: u8 = 0b0001;
    pub(super) const ARITHMETIC_RIGHT_SHIFT: u8 = 0b0010;
    pub(super) const ROTATE_LEFT: u8 = 0b0011;
    pub(super) const ROTATE_RIGHT: u8 = 0b0111;
}

mod bit_ops {
    pub(super) const ONE: u8 = 0x0;
    pub(super) const ALL: u8 = 0xf;

    pub(super) const AND: u8 = 0x8;
    pub(super) const OR: u8 = 0xe;
    pub(super) const XOR: u8 = 0x6;

    pub(super) const NAND: u8 = 0x7;
    pub(super) const NOR: u8 = 0x1;
    pub(super) const XNOR: u8 = 0x9;

    pub(super) const SWAP: u8 = 0xA;

    pub(super) const NOT_SRC: u8 = 0x5;
    pub(super) const NOT_DST: u8 = 0x3;

    pub(super) const SRC_AND_NOT_DST: u8 = 0x2;
    pub(super) const NOT_SRC_AND_DST: u8 = 0x4;
    pub(super) const SRC_OR_NOT_DST: u8 = 0xB;
    pub(super) const NOT_SRC_OR_DST: u8 = 0xD;
}

mod spec_ops {
    pub(super) const HORIZONTAL_ADD: u8 = 0b0000;
    pub(super) const MULTIPLY_SAT: u8 = 0b0001;
    pub(super) const MULTIPLY_LOW: u8 = 0b0010;
    pub(super) const MULTIPLY_HIGH: u8 = 0b0011;
    pub(super) const DIVIDE: u8 = 0b0100;
    pub(super) const RECIPROCAL_DIVIDE: u8 = 0b0101;
}
