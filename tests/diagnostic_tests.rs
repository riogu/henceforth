use std::{error::Error, fs, io};

use henceforth::{
    hfs::{run_until_with_warnings, utils::Phase},
    hfscheck::hfscheck::{Test, TestInput, generate_tests},
};
use libtest_mimic::{Arguments, Failed, Trial};

const FAILURE_TESTS_FOLDERS: &[(&str, Phase)] = &[
    ("tests/failure_tests/lexer", Phase::Lexer),
    ("tests/failure_tests/stack_analyzer", Phase::StackAnalyzer),
    ("tests/failure_tests/parser", Phase::Parser),
    ("tests/failure_tests/stack_assist", Phase::StackAssist),
];

fn generate_test_function(test: Box<dyn Test + Send + Sync>, phase: Phase) -> Box<dyn Fn() -> Result<(), Failed> + Send + Sync> {
    Box::new(move || {
        let (result, warnings) = run_until_with_warnings(test.path().to_str().unwrap(), phase, None);

        if test.is_warning() {
            let found = warnings.iter().any(|w| test.check(TestInput::Diagnostic(w.message(), w.get_line())));
            return if found {
                Ok(())
            } else {
                let seen: Vec<String> = warnings.iter().map(|w| w.message()).collect();
                Err(format!("expected warning not found, got: {:?}", seen).into())
            };
        }

        match result {
            Err(e) if test.is_error() => {
                if test.check(TestInput::Diagnostic(e.message(), e.get_line())) {
                    Ok(())
                } else {
                    Err(format!("different diagnostic found {}", e).into())
                }
            },
            Err(e) => {
                let hints = e.hints();
                let hint = hints.first().expect("[internal error] no hints found");
                if test.check(TestInput::Diagnostic(hint.message.clone(), e.get_line())) {
                    Ok(())
                } else {
                    Err(format!("different diagnostic found {}", e).into())
                }
            },
            Ok(_) => Err("no diagnostic found".into()),
        }
    })
}

fn get_tests() -> Result<Vec<Trial>, Box<dyn Error>> {
    let mut trials = Vec::new();
    for folder in FAILURE_TESTS_FOLDERS {
        let entries = fs::read_dir(folder.0)?.map(|res| res.map(|e| e.path())).collect::<Result<Vec<_>, io::Error>>()?;
        for entry in entries {
            let tests = generate_tests(&entry);
            for test in tests {
                if let Some(reason) = test.ignored_reason() {
                    let name = format!("SKIPPED:{} ({})", entry.to_str().unwrap(), reason);
                    trials.push(
                        Trial::test(name, || Err("skipped: required feature state not met".into())).with_ignored_flag(true),
                    );
                    continue;
                }

                let name = format!(
                    "{}:{}",
                    if test.is_error() {
                        "ERROR"
                    } else if test.is_warning() {
                        "WARNING"
                    } else {
                        "HINT"
                    },
                    entry.to_str().unwrap()
                );
                let trial = generate_test_function(test, folder.1);
                trials.push(Trial::test(name, trial));
            }
        }
    }
    return Ok(trials);
}

fn main() {
    let args = Arguments::from_args();
    let tests = get_tests();
    match tests {
        Ok(tests) => libtest_mimic::run(&args, tests).exit(),
        Err(e) => panic!("{}", e),
    };
}
