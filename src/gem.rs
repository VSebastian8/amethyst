// Module handling file loading and code parsing
// will also handle gem(import) resolution

use crate::ast::Ast;
use crate::cst::Cst;
use crate::desugar::Desugarer;
use crate::info::{Error, ErrorInfo, StringInfo};
use crate::lexer::Lexer;
use crate::parser::Parser;
use std::fs;
use std::path::{Path, PathBuf};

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

// Parses the AST for a new import
// TODO: add better search, currently searches the current folder for module only
// and inside a "gems" directory for gem + module
pub fn import_ast(gem: &Option<StringInfo>, module: &StringInfo) -> Result<Ast, ErrorInfo> {
    let dir = match gem {
        Some(gem) => {
            let gem_dir = Path::new("gems").join(gem.name.as_ref());
            if !gem_dir.exists() {
                return Err(ErrorInfo {
                    error: Error::Other {
                        msg: format!("Could not find gem {}", gem.name).into(),
                    },
                    info: Some(gem.info.clone()),
                });
            }
            gem_dir
        }
        None => PathBuf::new(),
    };
    let file = dir.join(module.name.as_ref()).with_added_extension("myst");
    if !file.exists() {
        return Err(ErrorInfo {
            error: Error::Other {
                msg: format!("Could not find module {}", module.name).into(),
            },
            info: Some(module.info.clone()),
        });
    }

    fs::read_to_string(file)
        .map(|code| parse_ast(&code))
        .map_err(|err| ErrorInfo {
            error: Error::Other {
                msg: format!("uhhh {}", err.to_string()).into(),
            },
            info: None,
        })
}
