# Wave2 Assembler

Assembler for the [Wave2](https://github.com/Meisaka/MeiVM2/) architecture.

### See also:
- https://github.com/Meisaka/MeiVM2/
- https://github.com/zeb-hicks/waverune
- https://marketplace.visualstudio.com/items?itemName=Nimphious.wave2-assembly

---
### Contents

- [Instruction Set](#instruction-set)
- [Banks](#banks)
- [Install](#install)
- [Usage](#usage)
- [Library](#library)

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
  -d, --decompile              Disassemble a Wave2 binary or whitespace-separated hex words into assembly
  -o, --output <OUTPUT>        Output file path, only logs to stdout if not set
  -l, --log-level <LOG_LEVEL>  Log level, valid values are: OFF, ERROR, WARN, INFO, DEBUG, TRACE [default: WARN]
  -h, --help                   Print help
```

### Decompiling

`-d` reads a Wave2 binary (detected by the `MWvm` magic) or hex words from the input (a file, or stdin when no input is given) and prints assembly that reassembles to the same words. Hex words may be separated by whitespace and may contain `;` comments. Banks are emitted as `.bank N` sections. Words that have no unambiguous instruction form are emitted as raw `!xxxx` words, which the assembler accepts as literal words.

```
waveasm -d program.bin -o program.wave
printf '0fd6 0000' | waveasm -d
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
