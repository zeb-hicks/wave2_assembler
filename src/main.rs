// #![feature(debug_closure_helpers)]
#![allow(clippy::uninlined_format_args)]

use clap::Parser as _;
use clap_stdin::FileOrStdin;
use eyre::Context as _;
use log::*;
use waveasm::{build_binary, BinaryVersion};

use std::fs;
use std::io::{Read, Write};
use std::path::PathBuf;
use util::CodePrinter;

mod util;

#[derive(clap::Parser)]
#[command(about = "WaveVM Assembly Compiler", long_about = None)]
struct Cli {
    /// Input file path
    #[arg(default_value = "-")]
    input: FileOrStdin<String>,
    /// Output as Wave2 binary format
    #[arg(short, long, default_value_t = false)]
    binary: bool,
    /// Binary format version to produce, valid values are: v1, v2
    #[arg(long, default_value_t = BinaryVersion::LATEST, requires = "binary")]
    binary_version: BinaryVersion,
    /// Output file path, only logs to stdout if not set
    #[arg(short, long)]
    output: Option<PathBuf>,
    /// Log level, valid values are: OFF, ERROR, WARN, INFO, DEBUG, TRACE
    #[arg(short, long, default_value_t = LevelFilter::Warn)]
    log_level: LevelFilter,
    /// Disassemble a Wave2 binary or whitespace-separated hex words into assembly
    #[arg(short, long, default_value_t = false, conflicts_with = "binary")]
    decompile: bool,
}

fn main() -> eyre::Result<()> {
    color_eyre::install()?;
    let cli = Cli::parse();
    simple_logger::SimpleLogger::new()
        .with_level(cli.log_level)
        .init()?;

    let filename = if cli.input.is_file() {
        cli.input.filename().to_string()
    } else {
        "stdin".to_string()
    };

    let mut reader = cli.input.into_reader()?;
    if cli.decompile {
        let mut bytes = Vec::new();
        reader.read_to_end(&mut bytes)?;
        let program = if bytes.starts_with(b"MWvm") {
            waveasm::parse_binary(&bytes)?
        } else {
            let text = String::from_utf8(bytes).context("hex input is not valid UTF-8")?;
            waveasm::AssembledProgram {
                memory: Vec::new(),
                code: waveasm::parse_hex_words(&text).map_err(|reason| eyre::eyre!(reason))?,
                banks: Default::default(),
                source_map: Default::default(),
            }
        };
        let source = waveasm::decompile(&program);
        match cli.output {
            Some(output) => {
                fs::write(&output, source).context("failed to write output file")?;
                info!("Wrote disassembly to \"{}\"", output.display());
            }
            None => print!("{source}"),
        }
        return Ok(());
    }

    let mut src_str: String = String::new();
    reader.read_to_string(&mut src_str)?;

    let program = match waveasm::assemble_with_filename(&src_str, &filename) {
        Ok(program) => program,
        Err(diagnostics) => {
            for diagnostic in diagnostics {
                println!("ERROR: {}", diagnostic.formatted_message);
            }
            error!("failed due to previous errors");
            return Ok(());
        }
    };
    let code_printer = CodePrinter(program.code.as_slice());
    let mem_printer = CodePrinter(program.memory.as_slice());
    info!("{:x}", code_printer);
    if let Some(output) = cli.output {
        if cli.binary {
            let buffer = build_binary(cli.binary_version, &program)?;
            fs::write(&output, buffer).context("failed to write output file")?;
            info!("Wrote compiled binary to \"{}\"", output.display());
        } else {
            fs::write(
                &output,
                format!(
                    "[memory]\n{:x}\n[code]\n{:x}{}",
                    mem_printer,
                    code_printer,
                    format_banks(&program)
                ),
            )
            .context("failed to write output file")?;
            info!("Wrote compiled hex to \"{}\"", output.display())
        }
    } else if cli.binary {
        let buffer = build_binary(cli.binary_version, &program)?;
        let arr = buffer.as_slice();
        std::io::stdout().write_all(arr)?;
        println!();
    } else if !program.memory.is_empty() {
        println!("[memory]\n{:x}", mem_printer);
        println!("[code]\n{:x}{}", code_printer, format_banks(&program));
    } else if !program.banks.is_empty() {
        println!("[code]\n{:x}{}", code_printer, format_banks(&program));
    } else if !program.code.is_empty() {
        println!("{:x}", code_printer);
    } else {
        println!("");
    }

    Ok(())
}

fn format_banks(program: &waveasm::AssembledProgram) -> String {
    program
        .banks
        .iter()
        .map(|(bank, words)| format!("\n[bank 0x{bank:04x}]\n{:x}", CodePrinter(words)))
        .collect()
}
