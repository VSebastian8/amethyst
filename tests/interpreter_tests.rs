use insta_cmd::{assert_cmd_snapshot, get_cargo_bin};
use rstest::rstest;
use std::process::Command;

#[rstest]
#[case("unicorn", "missing", "ABCDEF", 3)]
#[case("sample", "one", "1101", 0)]
#[case("sample", "zero", "0101", 1)]
#[case("sample", "other", "ABCD", 2)]
#[case("sample", "zero_two", "0AND0", 3)]
#[case("abc", "empty", "", 3)]
#[case("abc", "double", "AABBCC", 2)]
#[case("abc", "wrong", "AABCC", 3)]
#[case("abc", "long", "AAAAABBBBBCCCCC", 3)]
#[case("errors", "one", "HMMM", 3)]
fn interpreter_tests(
    #[case] filename: &str,
    #[case] testname: &str,
    #[case] tape: &str,
    #[case] verb: i32,
) {
    assert_cmd_snapshot!(
        format!("{}_{}", filename, testname),
        Command::new(get_cargo_bin("geode"))
            .arg("run")
            .arg(format!("tests/fixtures/{}.myst", filename))
            .arg("--tape")
            .arg(tape)
            .arg("-v")
            .arg(verb.to_string())
    );
}
