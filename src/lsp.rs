use std::error::Error;
use std::{collections::HashMap, rc::Rc};

// TODO: migrate to gen-lsp-types
use lsp_server::{Connection, ExtractError, Message, Notification, Request, RequestId, Response};
use lsp_types::{
    notification::{DidChangeTextDocument, DidOpenTextDocument, Notification as _},
    request::{Completion, DocumentDiagnosticRequest, Formatting, HoverRequest},
    CompletionItem, CompletionItemKind, CompletionOptions, CompletionParams, CompletionResponse,
    Diagnostic, DiagnosticOptions, DiagnosticSeverity, DidChangeTextDocumentParams,
    DidOpenTextDocumentParams, DocumentDiagnosticParams, DocumentDiagnosticReport,
    DocumentFormattingParams, Documentation, FullDocumentDiagnosticReport, Hover, HoverContents,
    HoverParams, HoverProviderCapability, InitializeParams, MarkupContent, MarkupKind, OneOf,
    Position, Range, RelatedFullDocumentDiagnosticReport, ServerCapabilities,
    TextDocumentSyncCapability, TextDocumentSyncKind, TextEdit, Url,
};

use crate::ast::{Ast, Automaton, Component, StateType};
use crate::cst::Cst;
use crate::desugar::Desugarer;
use crate::fair::{flatten_automata, FAIR};
use crate::format::{format, serialize, stringify};
use crate::gem;
use crate::info::*;

// Usefull info for the lsp for efficient responses
struct LspInfo {
    code: String,
    cst: Cst,
    errors: Vec<ErrorInfo>,
    idents: Vec<StringInfo>,
    descs: HashMap<Rc<str>, (Rc<str>, Rc<str>)>, // ident -> (typ, desc)
}

// Store the LSP info of each opened file
struct Docs(HashMap<Url, LspInfo>);

fn update_docs(docs: &mut Docs, uri: Url, code: String) {
    // Gather necessary info from the myst code
    let cst = gem::parse_cst(&code);
    let Ast {
        errors: syntax_errors,
        automata,
        ..
    } = Desugarer::new().desugar(cst.clone());
    let idents = extract_identifiers(&automata);
    let descs = extract_descriptions(&automata);
    let FAIR {
        errors: logic_errors,
        ..
    } = flatten_automata(automata);
    let errors: Vec<_> = syntax_errors
        .into_iter()
        .chain(logic_errors.into_iter())
        .collect();
    // Update the info for the current uri
    docs.0.insert(
        uri,
        LspInfo {
            code,
            cst,
            errors,
            idents,
            descs,
        },
    );
}

fn extract_identifiers(automata: &Vec<Automaton>) -> Vec<StringInfo> {
    let mut idents = vec![];
    for automaton in automata {
        idents.push(automaton.name.clone());
        for Component {
            geode,
            gem,
            blueprint,
            alias,
        } in &automaton.components
        {
            if let Some(geode) = geode {
                idents.push(geode.clone());
            }
            if let Some(gem) = gem {
                idents.push(gem.clone());
            }
            idents.push(blueprint.clone());
            idents.push(alias.clone());
        }
        for state in &automaton.states {
            idents.push(state.name.clone());
            if let StateType::State(parent, _, transitions) = &state.typ {
                if let Some(name) = parent {
                    idents.push(name.clone())
                }
                for transition in transitions {
                    idents.push(transition.state.0.clone());
                    if let Some(name) = &transition.state.1 {
                        idents.push(name.clone())
                    }
                }
            }
        }
    }
    idents
}

fn extract_descriptions(automata: &Vec<Automaton>) -> HashMap<Rc<str>, (Rc<str>, Rc<str>)> {
    let mut descs = HashMap::new();
    for automaton in automata {
        descs.insert(
            automaton.name.name.clone(),
            ("automaton".into(), automaton.desc.clone()),
        );
        for state in &automaton.states {
            descs.insert(
                state.name.name.clone(),
                ("state".into(), state.desc.clone()),
            );
        }
    }
    descs
}

pub fn run_lsp_server() -> Result<(), Box<dyn Error + Sync + Send>> {
    // Talk LSP over stdio
    let (connection, io_threads) = Connection::stdio();

    let capabilities = ServerCapabilities {
        text_document_sync: Some(TextDocumentSyncCapability::Kind(TextDocumentSyncKind::FULL)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        completion_provider: Some(CompletionOptions {
            resolve_provider: Some(false),
            trigger_characters: None,
            ..Default::default()
        }),
        definition_provider: Some(OneOf::Left(false)),
        diagnostic_provider: Some(lsp_types::DiagnosticServerCapabilities::Options(
            DiagnosticOptions {
                inter_file_dependencies: true,
                workspace_diagnostics: false,
                ..Default::default()
            },
        )),
        document_formatting_provider: Some(OneOf::Left(true)),
        ..Default::default()
    };
    let server_capabilities = serde_json::to_value(&capabilities)?;
    let initialize_params = connection.initialize(server_capabilities)?;
    let _params: InitializeParams = serde_json::from_value(initialize_params)?;

    run(connection, Docs(HashMap::new()))?;

    io_threads.join()?;
    Ok(())
}

fn run(connection: Connection, mut docs: Docs) -> Result<(), Box<dyn Error + Sync + Send>> {
    for msg in &connection.receiver {
        match msg {
            Message::Request(req) => {
                if connection.handle_shutdown(&req)? {
                    return Ok(());
                }
                handle_request(&connection, &mut docs, req)?;
            }
            Message::Notification(not) => {
                handle_notification(&mut docs, not);
            }
            Message::Response(_) => {
                // Never send requests to the client
            }
        }
    }
    Ok(())
}

fn handle_request(
    connection: &Connection,
    docs: &mut Docs,
    req: Request,
) -> Result<(), Box<dyn Error + Sync + Send>> {
    let req_id = req.id.clone();
    // Hover request
    let req = match cast_req::<HoverRequest>(req) {
        Ok((id, params)) => {
            let resp = hover(docs, params);
            connection
                .sender
                .send(Message::Response(Response::new_ok(id, resp)))?;
            return Ok(());
        }
        Err(ExtractError::JsonError { error, .. }) => {
            return send_invalid_params(connection, req_id, error)
        }
        Err(ExtractError::MethodMismatch(req)) => req,
    };
    // Autocompletion request
    let req = match cast_req::<Completion>(req) {
        Ok((id, params)) => {
            let resp = completion(docs, params);
            connection
                .sender
                .send(Message::Response(Response::new_ok(id, resp)))?;
            return Ok(());
        }
        Err(ExtractError::JsonError { error, .. }) => {
            return send_invalid_params(connection, req_id, error)
        }
        Err(ExtractError::MethodMismatch(req)) => req,
    };
    // Diagnostics request
    let req = match cast_req::<DocumentDiagnosticRequest>(req) {
        Ok((id, params)) => {
            let resp = diagnostic(docs, params);
            connection
                .sender
                .send(Message::Response(Response::new_ok(id, resp)))?;
            return Ok(());
        }
        Err(ExtractError::JsonError { error, .. }) => {
            return send_invalid_params(connection, req_id, error)
        }
        Err(ExtractError::MethodMismatch(req)) => req,
    };
    // Formatting request
    let req = match cast_req::<Formatting>(req) {
        Ok((id, params)) => {
            let resp = format_document(docs, params);
            connection
                .sender
                .send(Message::Response(Response::new_ok(id, resp)))?;
            return Ok(());
        }
        Err(ExtractError::JsonError { error, .. }) => {
            return send_invalid_params(connection, req_id, error)
        }
        Err(ExtractError::MethodMismatch(req)) => req,
    };
    // Unhandled method
    connection.sender.send(Message::Response(Response::new_err(
        req.id,
        lsp_server::ErrorCode::MethodNotFound as i32,
        format!("unhandled method: {}", req.method),
    )))?;
    Ok(())
}

fn send_invalid_params(
    connection: &Connection,
    id: RequestId,
    err: serde_json::Error,
) -> Result<(), Box<dyn Error + Sync + Send>> {
    connection.sender.send(Message::Response(Response::new_err(
        id,
        lsp_server::ErrorCode::InvalidParams as i32,
        err.to_string(),
    )))?;
    Ok(())
}

// Update the docs with the useful info from the code
fn handle_notification(docs: &mut Docs, not: Notification) {
    let (uri, code) = match not.method.as_str() {
        DidOpenTextDocument::METHOD => {
            if let Ok(p) = serde_json::from_value::<DidOpenTextDocumentParams>(not.params) {
                (p.text_document.uri, p.text_document.text)
            } else {
                return;
            }
        }
        DidChangeTextDocument::METHOD => {
            if let Ok(p) = serde_json::from_value::<DidChangeTextDocumentParams>(not.params) {
                if let Some(change) = p.content_changes.into_iter().last() {
                    (p.text_document.uri, change.text)
                } else {
                    return;
                }
            } else {
                return;
            }
        }
        _ => {
            return;
        }
    };
    update_docs(docs, uri, code);
}

fn hover(docs: &Docs, params: HoverParams) -> Option<Hover> {
    // Hover over known states/automata and show their description
    // TODO: distinguish states from different automata
    let uri = params.text_document_position_params.text_document.uri;
    let lsp_info = docs.0.get(&uri)?;
    let pos = params.text_document_position_params.position;
    // Find identifier at position
    let ident = lsp_info.idents.iter().find(|ident| {
        ident.info.line == pos.line
            && ident.info.from <= pos.character
            && ident.info.to >= pos.character
    })?;
    let (typ, desc) = lsp_info
        .descs
        .get(&ident.name)
        .cloned()
        .map(|(typ, desc)| {
            (
                typ,
                if desc.is_empty() {
                    "".into()
                } else {
                    // Pretty markdown formatting
                    format!("\n***\n{}", desc)
                },
            )
        })
        .unwrap_or(("".into(), "".into()));
    Some(Hover {
        contents: HoverContents::Markup(MarkupContent {
            kind: MarkupKind::Markdown,
            value: format!("```amethyst\n{} {}\n```{}", typ, ident.name, desc),
        }),
        range: None,
    })
}

fn completion(docs: &Docs, params: CompletionParams) -> CompletionResponse {
    // Show keywords and current states/aliases/automata
    // TODO: context sensitive completion
    let uri = params.text_document_position.text_document.uri;
    let keywords = ["automaton", "state", "initial", "accept", "reject", "as"];
    let lsp_info = docs.0.get(&uri);
    let vars: Vec<_> = lsp_info.map_or(vec![], |li| li.descs.iter().collect());
    // Agregate completion messages
    let mut completions = vec![];
    completions.extend(keywords.into_iter().map(|k| CompletionItem {
        label: k.into(),
        kind: Some(CompletionItemKind::KEYWORD),
        ..Default::default()
    }));
    completions.extend(vars.into_iter().map(|(name, (typ, desc))| CompletionItem {
        label: name.to_string(),
        kind: Some(match typ.as_ref() {
            "automaton" => CompletionItemKind::CLASS,
            "state" => CompletionItemKind::VARIABLE,
            _ => CompletionItemKind::TEXT,
        }),
        detail: Some(typ.to_string()),
        documentation: if desc.is_empty() {
            None
        } else {
            Some(Documentation::MarkupContent(MarkupContent {
                kind: MarkupKind::Markdown,
                value: desc.to_string(),
            }))
        },
        ..Default::default()
    }));
    // Return the LSP auto-completions
    CompletionResponse::Array(completions)
}

fn diagnostic(docs: &Docs, params: DocumentDiagnosticParams) -> Option<DocumentDiagnosticReport> {
    let uri = params.text_document.uri;
    let lsp_info = docs.0.get(&uri)?;
    // Find possible errors in the .myst file
    DocumentDiagnosticReport::Full(RelatedFullDocumentDiagnosticReport {
        full_document_diagnostic_report: FullDocumentDiagnosticReport {
            items: lsp_info
                .errors
                .iter()
                .flat_map(|err| error_diagnostic(&err))
                .collect(),
            ..Default::default()
        },
        ..Default::default()
    })
    .into()
}

fn error_diagnostic(err: &ErrorInfo) -> Option<Diagnostic> {
    match err.info {
        None => None,
        Some(Info { line, from, to }) => Some(Diagnostic {
            range: Range {
                start: Position {
                    line: line,
                    character: from,
                },
                end: Position {
                    line: line,
                    character: to,
                },
            },
            severity: Some(DiagnosticSeverity::ERROR),
            message: err.error.to_string(),
            ..Default::default()
        }),
    }
}

fn end_position(text: &str) -> Position {
    let line = text.matches('\n').count() as u32;
    let last_line = text.rsplit('\n').next().unwrap_or("");
    Position::new(line, last_line.encode_utf16().count() as u32)
}

fn format_document(docs: &Docs, params: DocumentFormattingParams) -> Option<Vec<TextEdit>> {
    let uri = params.text_document.uri;
    let lsp_info = docs.0.get(&uri)?;
    // Format the CST
    let formatted_cst = format(&lsp_info.cst);
    if formatted_cst == *lsp_info.cst {
        // No changes
        return Some(vec![]);
    }
    // Get formatted code
    let formatted_code = stringify(serialize(formatted_cst));
    // Replace the entire document in one edit
    Some(vec![TextEdit {
        range: Range::new(Position::new(0, 0), end_position(&lsp_info.code)),
        new_text: formatted_code,
    }])
}

fn cast_req<R>(req: Request) -> Result<(RequestId, R::Params), ExtractError<Request>>
where
    R: lsp_types::request::Request,
    R::Params: serde::de::DeserializeOwned,
{
    req.extract(R::METHOD)
}

#[cfg(test)]
mod tests {
    use super::*;
    use lsp_types::{FormattingOptions, TextDocumentIdentifier, TextDocumentPositionParams};
    use serde_json::json;

    const VALID: &str = include_str!("../tests/fixtures/abc.myst");
    const INVALID: &str =
        "automaton automaton { \nstate q0 { a/b;\n A/0, R -> q0}\n\n accept state huh\n}";

    fn uri() -> Url {
        Url::parse("file:///test.myst").unwrap()
    }

    fn docs_with(code: &str) -> Docs {
        let mut docs = Docs(HashMap::new());
        update_docs(&mut docs, uri(), code.to_string());
        docs
    }

    fn pos_in(code: &str, needle: &str) -> Position {
        for (line, text) in code.lines().enumerate() {
            if let Some(col) = text.find(needle) {
                return Position::new(line as u32, col as u32 + 1);
            }
        }
        panic!("`{needle}` not found in fixture");
    }

    fn doc_id() -> TextDocumentIdentifier {
        TextDocumentIdentifier { uri: uri() }
    }

    fn hover_params(position: Position) -> HoverParams {
        HoverParams {
            text_document_position_params: TextDocumentPositionParams {
                text_document: doc_id(),
                position,
            },
            work_done_progress_params: Default::default(),
        }
    }

    fn diag_params() -> DocumentDiagnosticParams {
        DocumentDiagnosticParams {
            text_document: doc_id(),
            identifier: None,
            previous_result_id: None,
            work_done_progress_params: Default::default(),
            partial_result_params: Default::default(),
        }
    }

    fn format_params() -> DocumentFormattingParams {
        DocumentFormattingParams {
            text_document: doc_id(),
            options: FormattingOptions::default(),
            work_done_progress_params: Default::default(),
        }
    }

    #[test]
    fn hover_on_automaton() {
        let docs = docs_with(VALID);
        let hover = hover(&docs, hover_params(pos_in(VALID, "validator")));
        insta::assert_json_snapshot!(hover);
    }

    #[test]
    fn completion_lists_keywords_and_symbols() {
        let docs = docs_with(VALID);
        let params = CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: doc_id(),
                position: Position::new(0, 0),
            },
            work_done_progress_params: Default::default(),
            partial_result_params: Default::default(),
            context: None,
        };
        let CompletionResponse::Array(items) = completion(&docs, params) else {
            panic!("expected array response");
        };
        // sorts to keep the snapshot deterministic
        let mut labels: Vec<_> = items.iter().map(|i| (i.label.clone(), i.kind)).collect();
        labels.sort_by(|a, b| a.0.cmp(&b.0));
        insta::assert_json_snapshot!(labels);
    }

    #[test]
    fn diagnostics_valid_file_is_clean() {
        let docs = docs_with(VALID);
        insta::assert_json_snapshot!(diagnostic(&docs, diag_params()));
    }

    #[test]
    fn diagnostics_invalid_file_reports_errors() {
        let docs = docs_with(INVALID);
        insta::assert_json_snapshot!(diagnostic(&docs, diag_params()));
    }

    #[test]
    fn formatting_replaces_whole_document() {
        // Mangle the whitespace so the formatter has something to change
        let messy = VALID.replace('\n', "\n\n   ");
        let docs = docs_with(&messy);
        let edits = format_document(&docs, format_params()).unwrap();
        assert_eq!(edits.len(), 1);
        assert_eq!(edits[0].range.end, end_position(&messy));
        insta::assert_json_snapshot!(edits);
    }

    #[test]
    fn unopened_document_returns_none() {
        let docs = Docs(HashMap::new());
        assert!(hover(&docs, hover_params(Position::new(0, 0))).is_none());
        assert!(diagnostic(&docs, diag_params()).is_none());
        assert!(format_document(&docs, format_params()).is_none());
    }

    #[test]
    fn hover_outside_identifier_returns_none() {
        let docs = docs_with(VALID);
        assert!(hover(&docs, hover_params(Position::new(9999, 0))).is_none());
    }

    fn start() -> Connection {
        let (server, client) = Connection::memory();
        std::thread::spawn(move || run(server, Docs(HashMap::new())).unwrap());
        client
    }

    fn error_code_for(method: &str, params: serde_json::Value) -> i32 {
        let client = start();
        client
            .sender
            .send(Message::Request(Request::new(
                1.into(),
                method.into(),
                params,
            )))
            .unwrap();
        let Message::Response(resp) = client.receiver.recv().unwrap() else {
            panic!("expected a response");
        };
        resp.error.expect("expected an error response").code
    }

    #[test]
    fn malformed_params_return_invalid_params() {
        let code = error_code_for("textDocument/hover", json!({}));
        assert_eq!(code, lsp_server::ErrorCode::InvalidParams as i32);
    }

    #[test]
    fn unknown_method_returns_method_not_found() {
        let code = error_code_for("foo/bar", json!(null));
        assert_eq!(code, lsp_server::ErrorCode::MethodNotFound as i32);
    }
}
