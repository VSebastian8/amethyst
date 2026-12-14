// Module handling file loading and code parsing
// will also handle gem(import) resolution

use crate::ast::Ast;
use crate::cst::Cst;
use crate::desugar::Desugarer;
use crate::info::{Error, ErrorInfo};
use crate::lexer::Lexer;
use crate::parser::Parser;
use std::fs;
use std::path::Path;

pub fn parse_cst(code: &str) -> Cst {
    let mut lexer = Lexer::new(code);
    let tokens = lexer.tokenize();

    let parser = Parser::new(tokens);
    parser.parse()
}

pub fn parse_ast(code: &str) -> Ast {
    let cst = parse_cst(code);
    let desugarer = Desugarer::new();
    desugarer.desugar(cst)
}

pub fn load_ast(file: &Path) -> Result<Ast, ErrorInfo> {
    fs::read_to_string(file)
        .map(|code| parse_ast(&code))
        .map_err(|err| ErrorInfo {
            error: Error::Other {
                msg: err.to_string().into(),
            },
            info: None,
        })
}
