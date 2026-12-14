use insta_cmd::{assert_cmd_snapshot, get_cargo_bin};
use rstest::rstest;
use std::process::Command;

#[rstest]
#[case("sample", "one", "1234", 3)]
#[case("sample", "zero", "0123", 3)]
#[case("abc", "empty", "", 0)]
#[case("abc", "double", "AABBCC", 1)]
#[case("abc", "wrong", "AABCC", 2)]
#[case("abc", "long", "AAAAABBBBBCCCCC", 3)]
fn compiler_tests(
    #[case] filename: &str,
    #[case] testname: &str,
    #[case] tape: &str,
    #[case] verb: i32,
) {
    let temp = tempfile::tempdir().unwrap();
    let status = Command::new(get_cargo_bin("geode"))
        .current_dir(temp.path())
        .arg("compile")
        .arg(std::fs::canonicalize(format!("tests/fixtures/{filename}.myst")).unwrap())
        .arg("--verbosity")
        .arg(verb.to_string())
        .arg("--output")
        .arg("main")
        .status()
        .unwrap();
    assert!(status.success());
    assert_cmd_snapshot!(
        format!("{}_{}", filename, testname),
        Command::new(temp.path().join("main")).arg(tape)
    );
}
