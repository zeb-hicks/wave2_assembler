// #![feature(debug_closure_helpers)]
#![allow(clippy::uninlined_format_args)]

use clap::Parser as _;
use clap_stdin::FileOrStdin;
use eyre::Context as _;
use log::*;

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
    /// Output file path, only logs to stdout if not set
    #[arg(short, long)]
    output: Option<PathBuf>,
    /// Log level, valid values are: OFF, ERROR, WARN, INFO, DEBUG, TRACE
    #[arg(short, long, default_value_t = LevelFilter::Warn)]
    log_level: LevelFilter,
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
    let mut src_str: String = String::new();
    reader.read_to_string(&mut src_str)?;

    let mut mem_lines = Vec::new();
    let mut in_code = true;

    for line in src_str.lines() {
        if line.trim().starts_with(".memory") {
            in_code = false;
        } else if line.trim().starts_with(".code") {
            in_code = true;
        } else {
            if !in_code {
                mem_lines.push(line.to_string());
            }
        }
    }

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
    let code = program.code;
    let mem = program.memory;
    let code_printer = CodePrinter(code.as_slice());
    let mem_printer = CodePrinter(mem.as_slice());
    info!("{:x}", code_printer);
    if let Some(output) = cli.output {
        if cli.binary {
            let buffer = build_buffer(mem_lines, code, mem)?;
            fs::write(&output, buffer).context("failed to write output file")?;
            info!("Wrote compiled binary to \"{}\"", output.display());
        } else {
            fs::write(
                &output,
                format!("[memory]\n{:x}\n[code]\n{:x}", mem_printer, code_printer),
            )
            .context("failed to write output file")?;
            info!("Wrote compiled hex to \"{}\"", output.display())
        }
    } else if cli.binary {
        let buffer = build_buffer(mem_lines, code, mem)?;
        let arr = buffer.as_slice();
        std::io::stdout().write_all(arr)?;
        println!();
    } else if !mem.is_empty() {
        println!("[memory]\n{:x}", mem_printer);
        println!("[code]\n{:x}", code_printer);
    } else if !code.is_empty() {
        println!("{:x}", code_printer);
    } else {
        println!("");
    }

    Ok(())
}

fn build_buffer(
    mem_lines: Vec<String>,
    code: Vec<u16>,
    mem: Vec<u16>,
) -> Result<Vec<u8>, eyre::Error> {
    let buffer: Vec<u8>;

    if mem_lines.len() > 0 {
        let mut header = b"MWvm\x01\0\0".to_vec();
        let memlen = 2 * mem.len() as u8;
        header[5] = header.len() as u8;
        header[6] = memlen + header[5];

        let code = code
            .iter()
            .flat_map(|&x| x.to_be_bytes())
            .collect::<Vec<u8>>();

        let mem = mem
            .iter()
            .flat_map(|&x| x.to_be_bytes())
            .collect::<Vec<u8>>();

        buffer = header
            .into_iter()
            .chain(mem)
            .chain(code)
            .collect::<Vec<u8>>();

        // fs::write(output, buffer).context("failed to write output file")?;
    } else {
        let mut header = b"MWvm\x01\0\0".to_vec();
        header[5] = header.len() as u8;
        header[6] = header.len() as u8;

        let code = code
            .iter()
            .flat_map(|&x| x.to_be_bytes())
            .collect::<Vec<u8>>();

        buffer = header.into_iter().chain(code).collect::<Vec<u8>>();

        // fs::write(output, buffer).context("failed to write output file")?;
    };

    Ok(buffer)
}
