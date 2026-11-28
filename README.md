# Wave2 Assembler

Assembler for the [Wave2](https://github.com/Meisaka/MeiVM2/) architecture.

### See also:
- https://github.com/Meisaka/MeiVM2/
- https://github.com/zeb-hicks/waverune
- https://marketplace.visualstudio.com/items?itemName=Nimphious.wave2-assembly

---
### Contents

- [Example](#example)
- [Instruction Set](#instruction-set)
- [Banks](#banks)
- [Install](#install)
- [Usage](#usage)
- [Library](#library)

<a name="example"></a>

Private memory (`0x0040`..`0x00ff`) only holds 192 words. Larger programs can place code in banks, which are mapped at `0x0100`..`0x02ff` by writing a bank id to the `CBK` register at `0x0311`.

```w2s
.code
set r5, $1234       ; r0-r6 are preserved across bank jumps
jmp :work           ; jumps into bank 2 via a generated trampoline

:done
halt

.bank 2             ; bank id 0x12 (0x10 + bank index), code starts at 0x0100
:work
set r0, $beef
jmp :done           ; private code is always visible, so this is a plain jump
```

- `.bank N` selects bank `N` (0..=255, bank id `0x10 + N`) for the code that follows, `.code` returns to private memory. Repeating a `.bank N` continues where that bank left off. A bank holds up to 512 words.
- `jmp`, `jeq` and `jne` to a label in a *different* bank jump through a five-word entry for that target and a shared nine-word trampoline, appended after private code. Repeated jumps to the same target share its entry. The trampoline preserves `r0`–`r6` and clears `ri.y`, `ri.z` and `ri.w` on a taken cross-bank jump; an untaken conditional jump does not use it. Private code, entries and trampoline must fit below `0x0100`.
- The shared trampoline saves `r6.x` in its own writable private code, so it is not reentrant. It writes zero and the destination bank to the two CBK mirrors at `0x0311` and `0x0312` in one vector store. This relies on the VM processing the `y` write before the `z` write, as the available MeiVM2 implementation does; the architecture documentation does not explicitly guarantee that order.
- Jumps within a bank, or from a bank to private memory, are direct.
- A label in a bank cannot be used as a `set` literal from another bank, since the raw address is only valid while that bank is selected.
- Binary output with banks requires `--binary-version v2`; see [Binary formats](#binary-formats).

<a name="install"></a>

## Install

Make sure rust is installed, and then run the following to install the latest published version:
```
cargo install waveasm
```

Or to install the latest git version directly:
```
cargo install --git https://github.com/zeb-hicks/wave2_assembler
```

<a name="usage"></a>

## Usage

```
waveasm [OPTIONS] <INPUT>

Arguments:
  <INPUT>  Input file path

Options:
  -b, --binary                 Output as Wave2 binary format
      --binary-version <VER>   Binary format version to produce (requires --binary), valid values are: v1, v2 [default: v2]
  -o, --output <OUTPUT>        Output file path, only logs to stdout if not set
  -l, --log-level <LOG_LEVEL>  Log level, valid values are: OFF, ERROR, WARN, INFO, DEBUG, TRACE [default: WARN]
  -h, --help                   Print help
```

<a name="binary-formats"></a>

### Binary formats

All binaries start with the magic `MWvm` followed by a version byte. Words are big-endian.

- **v1**: `MWvm 01 <memory offset: u8> <code offset: u8>`, then the memory words and code words. Limited to 255 bytes of header + memory.
- **v2**: `MWvm 02`, then a sequence of blocks, each `<type: u8> <length: u32> <data>`. Block types: `01` memory words (omitted if empty), `02` code words, `03` a bank (bank id as a u16, then the bank's code words; one block per bank).

The same formats are available from the library via `waveasm::build_binary(waveasm::BinaryVersion::V2, &program)`.

<a name="library"></a>

## Library

The `waveasm` package also exposes an in-process assembler API:

Library consumers can omit the CLI and its dependencies by disabling default
features:

```toml
[dependencies]
waveasm = { version = "0.3.1", default-features = false }
```

The CLI is enabled by default for normal builds and installs.

```rust
fn main() -> Result<(), String> {
    let source = ".code\nnop\n";
    let program = waveasm::assemble(source)?;

    println!("Code: {:?}", program.code);
    println!("Memory: {:?}", program.memory);
    Ok(())
}
```

Use `assemble_with_diagnostics` for structured diagnostics with UTF-8 byte
spans, or `assemble_with_filename` to include a source filename in formatted
diagnostics. The returned source map uses zero-based source line numbers and
Wave2 instruction addresses.
