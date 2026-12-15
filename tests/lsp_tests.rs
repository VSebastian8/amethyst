use insta_cmd::get_cargo_bin;
use lsp_server::{Message, Notification, Request, Response};
use serde_json::json;
use std::io::BufReader;
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

struct Client {
    child: Child,
    stdin: ChildStdin,
    stdout: BufReader<ChildStdout>,
}

impl Client {
    fn start() -> Self {
        let mut child = Command::new(get_cargo_bin("geode"))
            .arg("server")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let stdin = child.stdin.take().unwrap();
        let stdout = BufReader::new(child.stdout.take().unwrap());
        let mut c = Client {
            child,
            stdin,
            stdout,
        };

        // initialize -> response -> initialized
        c.request(
            0,
            "initialize",
            json!({"processId": null, "rootUri": null, "capabilities": {}}),
        );
        c.response();
        c.notify("initialized", json!({}));
        c
    }

    fn send(&mut self, msg: Message) {
        msg.write(&mut self.stdin).unwrap();
    }

    fn request(&mut self, id: i32, method: &str, params: serde_json::Value) {
        self.send(Message::Request(Request::new(
            id.into(),
            method.into(),
            params,
        )));
    }

    fn notify(&mut self, method: &str, params: serde_json::Value) {
        self.send(Message::Notification(Notification::new(
            method.into(),
            params,
        )));
    }

    fn response(&mut self) -> Response {
        match Message::read(&mut self.stdout).unwrap() {
            Some(Message::Response(r)) => r,
            other => panic!("expected a response, got {other:?}"),
        }
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        // stop server after a test fails
        let _ = self.child.kill();
    }
}

#[test]
fn open_then_diagnose() {
    let mut c = Client::start();
    let uri = "file:///t.myst";
    let code = std::fs::read_to_string("tests/fixtures/abc.myst").unwrap();
    c.notify(
        "textDocument/didOpen",
        json!({"textDocument": {
            "uri": uri, "languageId": "myst", "version": 1, "text": code
        }}),
    );
    c.request(
        1,
        "textDocument/diagnostic",
        json!({"textDocument": {"uri": uri}}),
    );
    let resp = c.response();
    assert!(resp.error.is_none());
    insta::assert_json_snapshot!(resp.result);
}

#[test]
fn shutdown_exits_cleanly() {
    let mut c = Client::start();
    c.request(1, "shutdown", json!(null));
    assert!(c.response().error.is_none());
    c.notify("exit", json!(null));
    let status = c.child.wait().unwrap();
    assert!(status.success());
}
