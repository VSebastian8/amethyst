use clap::builder::styling;
use clap::*;
use std::path::PathBuf;

const STYLES: styling::Styles = styling::Styles::styled()
    .header(styling::AnsiColor::Green.on_default().bold())
    .usage(styling::AnsiColor::Green.on_default().bold())
    .literal(styling::AnsiColor::Blue.on_default().bold())
    .placeholder(styling::AnsiColor::Cyan.on_default());

#[derive(Parser, Debug)]
#[command(name = "geode")]
#[command(version = "2.0.0")]
#[command(about = "Amethyst Compiler/Interpreter", long_about = None)]
#[command(styles = STYLES)]
pub struct Cli {
    #[command(subcommand)]
    pub command: Command,
}

#[derive(Subcommand, Debug)]
pub enum Command {
    /// Runs the interpreter
    #[command(aliases=["r"])]
    Run {
        /// Amethyst input file (.myst)
        input: PathBuf,
        /// Turing Machine to execute
        #[arg(long, short, value_name = "AUTOMATON", default_value = "main")]
        start: String,
        /// Input tape content
        #[arg(
            long,
            short,
            value_name = "SYMBOLS",
            default_value = "",
            hide_default_value = true
        )]
        tape: String,
        /// Verbosity level
        #[arg(long, short, default_value = "0")]
        verbosity: i32,
    },
    /// Checks that the input file is correct
    #[command(aliases=["t"])]
    Test {
        /// Amethyst input file (.myst)
        input: PathBuf,
    },
    /// Lists all available automata
    #[command(aliases=["ls"])]
    List {
        /// Amethyst input file (.myst)
        input: PathBuf,
        /// List both automata and their states
        #[arg(long, short)]
        all: bool,
        /// Display descriptions
        #[arg(long, short)]
        desc: bool,
    },
    /// LSP
    #[command(aliases=["s"])]
    Server {
        /// Communicate over stdio (currently the only transport supported)
        #[arg(long)]
        stdio: bool,
    },
    /// Compile specified automaton into a linux binary
    #[command(aliases=["c"])]
    Compile {
        /// Amethyst input file (.myst)
        input: PathBuf,
        /// Output executable path
        #[arg(short, long)]
        output: Option<PathBuf>,
        /// Turing Machine to compile
        #[arg(long, short, value_name = "AUTOMATON")]
        start: Option<String>,
        /// Maximum tape size
        #[arg(long, short, default_value = "256")]
        memory: usize,
        /// Prints debug information
        #[arg(long, short)]
        debug: bool,
        /// Verbosity level
        #[arg(long, short, default_value = "0")]
        verbosity: i32,
    },
}
