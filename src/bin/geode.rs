use std::path::PathBuf;

use amethyst::ast::Ast;
use amethyst::cli::{Cli, Command};
use amethyst::compiler::read_and_compile;
use amethyst::gem;
use amethyst::interpreter::Interpreter;
use amethyst::lsp::run_lsp_server;
use clap::Parser;

fn main() {
    let args = Cli::parse();
    match args.command {
        Command::Test { ref input } => {
            // Instantiate the interpreter with all automata
            let mut interpreter = Interpreter::new(0);
            if let Err(errors) = interpreter.load_all(input) {
                println!(
                    "Loading file {} failed, encountered errors:",
                    input.display()
                );
                for e in errors {
                    e.print_context();
                    println!("{}", e.error);
                }
                std::process::exit(1);
            }
            println!("Ok, no errors found");
        }
        Command::List { input, all, desc } => match gem::load_ast(&input) {
            Err(err) => {
                println!("Error: {}", err.error);
                return;
            }
            Ok(Ast { automata, .. }) => {
                println!("Automata:");
                for automaton in automata {
                    println!("- {}", automaton.name.name);
                    if desc && automaton.desc.as_ref() != "" {
                        for line in automaton.desc.lines() {
                            println!("  // {}", line);
                        }
                    }
                    if all {
                        println!("  States:");
                        for state in automaton.states {
                            println!("  - {}", state.name.name);
                            if desc && state.desc.as_ref() != "" {
                                for line in state.desc.lines() {
                                    println!("      // {}", line);
                                }
                            }
                        }
                    }
                }
            }
        },
        Command::Run {
            input,
            start,
            tape,
            verbosity,
        } => {
            // Instantiate the interpreter with starting automaton
            let mut interpreter = Interpreter::new(verbosity);
            if let Err(errors) = interpreter.load(&input, start.clone().into()) {
                println!(
                    "Loading file {} failed, encountered errors:",
                    input.display()
                );
                for e in errors {
                    e.print_context();
                    println!("{}", e.error);
                }
                std::process::exit(1);
            }
            // Run the interpreter on the input symbols
            if let Err(e) = interpreter.run(&start.as_str(), &tape.as_str()) {
                println!("Error: {}", e);
                std::process::exit(1);
            }
        }
        Command::Server { .. } => {
            if let Err(err) = run_lsp_server() {
                eprintln!("Error: {err}");
                std::process::exit(1);
            }
        }
        Command::Compile {
            input,
            start,
            memory,
            verbosity,
            debug,
            output,
        } => {
            // Compile the amethyst code and report possible errors
            if let Err(errors) = read_and_compile(
                &input,
                &output.unwrap_or_else(|| PathBuf::from(start.clone().unwrap_or("main".into()))),
                start,
                memory as u64,
                debug,
                verbosity,
            ) {
                println!(
                    "Compiling file {} failed, encountered errors:",
                    input.display()
                );
                for e in errors {
                    e.print_context();
                    println!("{}", e.error);
                }
                std::process::exit(1);
            }
        }
    }
}
