use crate::ast::Ast;
use crate::compiler::compile_program;
use crate::elf::*;
use crate::fair::{flatten_automaton, FAIR};
use crate::gem::load_ast;
use crate::{codegen::*, info};

use std::collections::HashMap;
use std::fs;
use std::path::Path;
use std::rc::Rc;

pub fn read_and_compile(
    input: &Path,
    output: &Path,
    start: Option<String>,
    memory: u64,
    debug: bool,
    verbosity: i32,
) -> Result<(), Vec<info::ErrorInfo>> {
    let Ast {
        automata,
        errors: syntax_errors,
        ..
    } = match load_ast(input) {
        Ok(ast) => ast,
        Err(err) => return Err(vec![err]),
    };
    let automaton = start
        .map(|a| a.into())
        .unwrap_or(automata[0].name.name.clone());
    let ir = flatten_automaton(automata, automaton.clone());
    let errors: Vec<_> = syntax_errors
        .into_iter()
        .chain(ir.errors.clone().into_iter())
        .collect();
    if !errors.is_empty() {
        return Err(errors);
    } else {
        compile(output, ir, automaton, memory, debug, verbosity);
        Ok(())
    }
}

pub fn compile(
    output: &Path,
    ir: FAIR,
    automaton: Rc<str>,
    memory: u64,
    debug: bool,
    verbosity: i32,
) {
    //    Layout, in order: [ELF headers] [write_char] [exit] [_start] [tape] [strings] [compiled program]
    let write_str_addr = BASE_ADDR + HEADER_SIZE;
    let exit_addr = write_str_addr + WRITE_STR.len() as u64;
    let start_stub_addr = exit_addr + EXIT_PROCESS.len() as u64;
    let tape_addr = start_stub_addr + 17;
    let string_table_addr = tape_addr + memory;

    // All printed strings
    let mut string_table: Vec<u8> = Vec::new();
    let mut string_addrs: HashMap<Rc<str>, (u64, usize)> = HashMap::new();
    let mut strings: Vec<Rc<str>> =
        Vec::from(["\n", "->", "|", "^", "@", "..", " ", ":"].map(|s| (*s).into()));
    strings.extend(
        [
            "Accept",
            "Reject",
            "Invalid character `",
            "` in input!",
            "Automaton: ",
            "Start tape: ",
            "End tape: ",
        ]
        .map(|s| (*s).into()),
    );
    strings.push(automaton.clone());
    strings.push(format!("Memory limit {} exceeded!\n", memory).into());
    strings.extend(ir.transition_states.clone().into_iter());
    strings.extend(ir.accept_states.clone().into_iter());
    strings.extend(ir.reject_states.clone().into_iter());

    for string in strings {
        let offset = string_table_addr + string_table.len() as u64;
        string_table.extend_from_slice(string.as_bytes());
        string_addrs.insert(string.clone(), (offset, string.as_bytes().len()));
    }

    let program_addr = string_table_addr + string_table.len() as u64;

    if debug {
        println!("Layout:");
        println!("- trampolines: write @ {write_str_addr:#x} exit @ {exit_addr:#x} start @ {start_stub_addr:#x}");
        println!("- tape buffer        @ {tape_addr:#x} ({memory} bytes)");
        println!("- string pool        @ {string_addrs:?}");
        println!("- compiled program   @ {program_addr:#x}\n");
    }

    // Compile the program with Cranelift
    let compiled_program = compile_program(
        ir,
        automaton,
        memory,
        tape_addr,
        write_str_addr,
        exit_addr,
        string_addrs,
        debug,
        verbosity,
    );

    // Assemble the final segment contents, then hand-write the ELF wrapper around it.
    let mut code = Vec::new();
    code.extend_from_slice(&WRITE_STR);
    code.extend_from_slice(&EXIT_PROCESS);
    let entry_offset = code.len() as u64; // _start begins here -- this is the real ELF entry point
    code.extend_from_slice(&start_stub(program_addr));
    code.extend(std::iter::repeat(0u8).take(memory as usize)); // zeroed tape
    code.extend_from_slice(&string_table); // literal debug-string bytes
    code.extend_from_slice(&compiled_program);

    let elf_bytes = build_executable(&code, entry_offset);

    // Write the file and mark it executable
    fs::write(output, &elf_bytes).expect("failed to write output file");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = fs::metadata(output).unwrap().permissions();
        perms.set_mode(0o755);
        fs::set_permissions(output, perms).unwrap();
    }

    println!("Succesfully compiled ./{}", output.display());
}
