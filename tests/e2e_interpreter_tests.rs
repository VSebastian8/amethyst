use insta_cmd::{assert_cmd_snapshot, get_cargo_bin};
use rstest::rstest;
use std::process::Command;

#[rstest]
#[case("unicorn", "missing", "ABCDEF")]
#[case("sample", "one", "1101")]
#[case("sample", "zero", "0101")]
#[case("abc", "empty", "")]
#[case("abc", "double", "AABBCC")]
#[case("abc", "wrong", "AABCC")]
#[case("abc", "long", "AAAAABBBBBCCCCC")]
#[case("errors", "one", "HMMM")]
fn interpreter_tests(#[case] filename: &str, #[case] testname: &str, #[case] tape: &str) {
    assert_cmd_snapshot!(
        format!("{}_{}", filename, testname),
        Command::new(get_cargo_bin("geode"))
            .arg("run")
            .arg(format!("tests/fixtures/{}.myst", filename))
            .arg("--tape")
            .arg(tape)
            .arg("-v")
            .arg("3")
    );
}
