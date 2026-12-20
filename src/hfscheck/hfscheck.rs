use std::{collections::HashMap, fs, path::PathBuf};

use crate::{
    hfs::{O0, OptPipeline},
    hfscheck::{
        diagnostic_parser::DiagnosticParser,
        ir_check::{IrCheck, IrTest},
    },
};

#[derive(Debug, PartialEq, Clone)]
pub enum CheckKind {
    Plain(String),
    Block(String),
    Next(String),
    Same(String),
    Not(String),
    Count(usize, String),
}

#[derive(PartialEq, Debug)]
pub enum DiagnosticAssertionKind {
    Error,
    Warning,
    Hint,
}

#[derive(Debug, PartialEq)]
pub enum Assertion<'a> {
    Diagnostic(&'a PathBuf, usize, String, DiagnosticAssertionKind),
    CheckFn { path: &'a PathBuf, name: String, checks: Vec<CheckKind>, pipelines: Vec<String> },
    Compile(&'a PathBuf),
    Skipped(&'a PathBuf, usize, String),
}

#[derive(Debug, Clone)]
pub enum HfsRegex {
    Text(String),
    SingleChar,
    Wildcard,
    Range(char, char),
    List(Vec<char>),
}

pub enum TestInput {
    Diagnostic(String, usize),
    Ir(String),
    Compile,
}

pub trait Test {
    fn check(&self, input: TestInput) -> bool;
    fn path(&self) -> &PathBuf;
    fn is_error(&self) -> bool {
        panic!("[internal error] cannot call is_error on a non-diagnostic test")
    }
    fn is_warning(&self) -> bool {
        panic!("[internal error] cannot call is_warning on a non-diagnostic test")
    }

    fn ignored_reason(&self) -> Option<&str> {
        None
    }
}

pub struct SkippedTest {
    path: PathBuf,
    line: usize,
    reason: String,
}

impl Test for SkippedTest {
    fn check(&self, _: TestInput) -> bool {
        false
    }
    fn path(&self) -> &PathBuf {
        &self.path
    }
    fn ignored_reason(&self) -> Option<&str> {
        Some(&self.reason)
    }
}

type HfsRegexFn = Box<dyn Fn(String) -> bool + Send + Sync + 'static>;

impl HfsRegex {
    fn new(pattern: &str) -> Self {
        match pattern {
            "*" => HfsRegex::Wildcard,
            "." => HfsRegex::SingleChar,
            text if text.starts_with('[') && text.ends_with(']') => {
                let inner = &text[1..text.len() - 1];
                let mut chars = inner.chars();
                match (chars.next(), chars.next(), chars.next()) {
                    (Some(a), Some('-'), Some(b)) => HfsRegex::Range(a, b),
                    _ => panic!("invalid range syntax"),
                }
            },
            text if text.starts_with('{') && text.ends_with('}') => {
                let inner = &text[1..text.len() - 1];
                let chars: Vec<char> = inner.split(',').map(|s| s.chars().next().expect("empty list item")).collect();
                HfsRegex::List(chars)
            },
            text => HfsRegex::Text(text.to_string()),
        }
    }

    fn matches(&self, msg: &str) -> Option<usize> {
        match self {
            HfsRegex::Text(text) => msg.find(text).map(|i| i + text.len()),
            HfsRegex::SingleChar => Some(1),
            HfsRegex::Wildcard => Some(0),
            HfsRegex::Range(a, b) => msg.chars().position(|c| c >= *a && c <= *b).map(|i| i + 1),
            HfsRegex::List(items) => msg.chars().position(|c| items.contains(&c)).map(|i| i + 1),
        }
    }
    pub fn parse(
        message: String,
        current_bindings: &HashMap<String, Vec<HfsRegex>>,
    ) -> (HfsRegexFn, HashMap<String, Vec<HfsRegex>>) {
        let mut patterns: Vec<HfsRegex> = Vec::new();
        let mut chars = message.chars().peekable();
        let mut bindings = HashMap::new();
        while let Some(ch) = chars.next() {
            match ch {
                ' ' => continue,
                '[' if chars.next_if(|c| c == &'[').is_some() => {
                    let mut inner = String::new();
                    let mut depth = 1;
                    loop {
                        match chars.next() {
                            Some('[') => {
                                depth += 1;
                                inner.push('[');
                            },
                            Some(']') => {
                                if depth == 1 {
                                    chars.next();
                                    break;
                                }
                                depth -= 1;
                                inner.push(']');
                            },
                            Some(c) => inner.push(c),
                            None => break,
                        }
                    }
                    match inner.split_once(":") {
                        Some((var, regex)) => {
                            let binding_pats = HfsRegex::parse_inner(regex.to_string());
                            patterns.extend(binding_pats.iter().cloned());
                            bindings.insert(var.to_string(), binding_pats);
                        },
                        // [[VAR]] corresponds to the usage of the binding, so we replace it with its patterns
                        None => match current_bindings.get(&inner) {
                            Some(regex) => patterns.extend(regex.iter().cloned()),
                            None => match bindings.get(&inner) {
                                Some(regex) => patterns.extend(regex.iter().cloned()),
                                None => panic!("invalid binding: {}", inner),
                            },
                        },
                    }
                },

                '{' => {
                    if chars.next_if(|c| c == &'{').is_some() {
                        let inner_chars = {
                            let mut inner = String::new();
                            let mut depth = 1;
                            loop {
                                match chars.next() {
                                    Some('{') => {
                                        depth += 1;
                                        inner.push('{');
                                    },
                                    Some('}') => {
                                        if depth == 1 {
                                            chars.next();
                                            break;
                                        }
                                        depth -= 1;
                                        inner.push('}');
                                    },
                                    Some(c) => inner.push(c),
                                    None => break,
                                }
                            }
                            inner
                        };
                        patterns.append(&mut HfsRegex::parse_inner(inner_chars));
                    }
                },
                c => {
                    let mut text = String::from(c);
                    while let Some(c) = chars.next_if(|c| !matches!(c, ' ' | '[' | '{' | '*' | '.')) {
                        text.push(c);
                    }
                    patterns.push(HfsRegex::new(&text));
                },
            }
        }
        let regex_fn = HfsRegex::generate_regex_function(patterns);
        return (regex_fn, bindings);
    }

    fn parse_inner(inner_chars: String) -> Vec<HfsRegex> {
        let mut patterns = Vec::new();
        let mut inner = inner_chars.chars().peekable();
        while let Some(ch) = inner.next() {
            match ch {
                ' ' => continue,
                '*' => patterns.push(HfsRegex::Wildcard),
                '.' => patterns.push(HfsRegex::SingleChar),
                '[' => {
                    let mut range = String::new();
                    while let Some(c) = inner.next_if(|c| c != &']') {
                        range.push(c);
                    }
                    inner.next();
                    patterns.push(HfsRegex::new(&format!("[{}]", range)));
                },
                '{' => {
                    let mut list = String::new();
                    while let Some(c) = inner.next_if(|c| c != &'}') {
                        list.push(c);
                    }
                    inner.next();
                    patterns.push(HfsRegex::new(&format!("{{{}}}", list)));
                },
                c => {
                    let mut text = String::from(c);
                    while let Some(c) = inner.next_if(|c| !matches!(c, ' ' | '[' | '*' | '.')) {
                        text.push(c);
                    }
                    patterns.push(HfsRegex::new(&text));
                },
            }
        }
        return patterns;
    }

    fn generate_regex_function(patterns: Vec<HfsRegex>) -> HfsRegexFn {
        Box::new(move |msg: String| {
            let mut last_found_pos = 0;
            for pattern in &patterns {
                match pattern.matches(&msg[last_found_pos..]) {
                    Some(pos) => last_found_pos += pos,
                    None => return false,
                }
            }
            true
        })
    }
}

fn split_feature_flag(msg: &str) -> (&str, Option<&str>) {
    let after_quote = msg.rfind('"').map_or(0, |i| i + 1);
    match msg[after_quote..].find("--feature") {
        Some(i) => {
            let start = after_quote + i;
            let name = msg[start + "--feature".len()..].trim();
            (msg[..start].trim_end(), Some(name))
        },
        None => (msg, None),
    }
}

fn feature_enabled(name: &str) -> bool {
    match name {
        "hfs-assert" => cfg!(feature = "hfs-assert"),
        other => panic!("unknown feature in test comment: {other}"),
    }
}

fn feature_requirement_met(requirement: Option<&str>) -> bool {
    match requirement {
        None => true,
        Some(req) => match req.strip_prefix('!') {
            Some(name) => !feature_enabled(name),
            None => feature_enabled(req),
        },
    }
}

pub fn find_assertions<'a>(path: &'a PathBuf, text: String) -> Vec<Assertion<'a>> {
    let comment_lines = text.lines().map(String::from).collect::<Vec<String>>();
    let mut assertions: Vec<Assertion> = Vec::new();
    let mut curr_check_fn = None;
    let mut curr_opt_pipelines: Vec<String> = Vec::new();
    for (line_number, line_string) in comment_lines.iter().enumerate() {
        let mut chars_iter = line_string.chars().peekable();
        let mut line_column = 1;
        while let Some(ch) = chars_iter.next() {
            match ch {
                '/' => {
                    line_column += 1;
                    if let Some(_) = chars_iter.next_if_eq(&'/') {
                        line_column += 1;
                        if let Some(char) = chars_iter.next() {
                            match char {
                                '?' => {
                                    let rest = &line_string[line_column..].trim_start_matches(' ');
                                    let (kind, msg) = rest.split_once(' ').unwrap_or((rest, ""));
                                    match kind {
                                        "ERROR" | "HINT" | "WARNING" => {
                                            let (msg, feature) = split_feature_flag(msg);
                                            if feature_requirement_met(feature) {
                                                let diagnostic_kind = match kind {
                                                    "ERROR" => DiagnosticAssertionKind::Error,
                                                    "HINT" => DiagnosticAssertionKind::Hint,
                                                    _ => DiagnosticAssertionKind::Warning,
                                                };
                                                assertions.push(Assertion::Diagnostic(
                                                    path,
                                                    line_number + 1,
                                                    msg.to_string(),
                                                    diagnostic_kind,
                                                ));
                                            } else {
                                                let reason = format!("requires --feature {}", feature.unwrap());
                                                assertions.push(Assertion::Skipped(path, line_number + 1, reason));
                                            }
                                        },
                                        "COMPILE" => assertions.push(Assertion::Compile(path)),
                                        "CHECK" => {
                                            let (check_kind, msg) = msg.split_once(' ').unwrap_or((msg, ""));
                                            let kind = match check_kind {
                                                "FN" => {
                                                    if let Some(pending) = curr_check_fn.take() {
                                                        assertions.push(pending);
                                                    }

                                                    curr_check_fn = Some(Assertion::CheckFn {
                                                        path,
                                                        name: msg.trim_matches('"').to_string(),
                                                        checks: Vec::new(),
                                                        pipelines: curr_opt_pipelines.clone(),
                                                    });
                                                    continue;
                                                },
                                                "BLOCK" => CheckKind::Block(msg.trim_matches('"').trim().to_string()),
                                                "NEXT" => CheckKind::Next(msg.trim_matches('"').trim().to_string()),
                                                "SAME" => CheckKind::Same(msg.trim_matches('"').trim().to_string()),
                                                "NOT" => CheckKind::Not(msg.trim_matches('"').trim().to_string()),
                                                "COUNT" => {
                                                    let (n, rest) = msg.split_once(' ').unwrap_or(("0", ""));
                                                    CheckKind::Count(
                                                        n.parse().unwrap_or(0),
                                                        rest.trim_matches('"').trim().to_string(),
                                                    )
                                                },
                                                _ => {
                                                    if msg.len() > 0 {
                                                        CheckKind::Plain(
                                                            (check_kind.to_string() + " " + msg)
                                                                .trim_matches('"')
                                                                .trim()
                                                                .to_string(),
                                                        )
                                                    } else {
                                                        CheckKind::Plain(
                                                            (check_kind.to_string()).trim_matches('"').trim().to_string(),
                                                        )
                                                    }
                                                },
                                            };
                                            if let Some(Assertion::CheckFn { checks, .. }) = curr_check_fn.as_mut() {
                                                checks.push(kind);
                                            }
                                        },
                                        "OPT" => {
                                            curr_opt_pipelines.push(msg.to_string());
                                        },
                                        _ => {},
                                    }
                                },
                                _ => {},
                            }
                        }
                    }
                },
                _ => line_column += 1,
            }
        }
    }
    if let Some(pending) = curr_check_fn.take() {
        assertions.push(pending);
    }

    return assertions;
}

pub struct CompileTest {
    path: PathBuf,
}

impl Test for CompileTest {
    // check is unused by CompileTest, we don't actually want to check for
    // conditions other than it compiling (this part is done in the trial generation)
    fn check(&self, _: TestInput) -> bool {
        true
    }

    fn path(&self) -> &PathBuf {
        &self.path
    }
}

pub fn generate_tests(path: &PathBuf) -> Vec<Box<dyn Test + Send + Sync>> {
    let assertions = find_assertions(path, fs::read_to_string(path).expect("Could not read file."));
    let mut tests: Vec<Box<dyn Test + Send + Sync>> = Vec::new();
    for assertion in assertions {
        match assertion {
            Assertion::Diagnostic(path, line, diagnostic, is_error) => {
                tests.push(Box::new(DiagnosticParser::generate_test(path, line, diagnostic, is_error)))
            },
            Assertion::CheckFn { path, name, checks, pipelines } => {
                let mut dump = false;
                let mut parsed_pipelines: Vec<(Box<dyn OptPipeline + Send + Sync>, bool)> = pipelines
                    .iter()
                    .map(IrCheck::parse_pipeline)
                    .map(|(pipeline, iterative, dump_)| {
                        dump |= dump_; // if any are true, dump
                        (pipeline, iterative)
                    })
                    .collect();
                if parsed_pipelines.len() == 0 {
                    parsed_pipelines = vec![(Box::new(O0::new()), false)]
                }
                tests.push(Box::new(IrCheck::generate_test(path, name, checks, parsed_pipelines, dump)));
            },
            Assertion::Compile(path) => tests.push(Box::new(CompileTest { path: path.clone() })),
            Assertion::Skipped(path, line, reason) => tests.push(Box::new(SkippedTest { path: path.clone(), line, reason })),
        }
    }
    tests
}

pub fn generate_ir_tests(path: &PathBuf) -> Vec<Box<IrTest>> {
    let assertions = find_assertions(path, fs::read_to_string(path).expect("Could not read file."));
    let mut tests = Vec::new();
    for assertion in assertions {
        if let Assertion::CheckFn { path, name, checks, pipelines } = assertion {
            let mut dump = false;
            let mut parsed_pipelines: Vec<(Box<dyn OptPipeline + Send + Sync>, bool)> = pipelines
                .iter()
                .map(IrCheck::parse_pipeline)
                .map(|(pipeline, iterative, dump_)| {
                    dump |= dump_; // if any are true, dump
                    (pipeline, iterative)
                })
                .collect();
            if parsed_pipelines.len() == 0 {
                parsed_pipelines = vec![(Box::new(O0::new()), false)];
            }
            tests.push(Box::new(IrCheck::generate_test(path, name, checks, parsed_pipelines, dump)));
        }
    }
    tests
}

#[cfg(test)]
mod assertion_tests {
    use std::{fs, path::PathBuf};

    use crate::hfscheck::hfscheck::{Assertion, CheckKind, DiagnosticAssertionKind, find_assertions, split_feature_flag};

    #[test]
    fn test_finds_diagnostic() {
        let path = PathBuf::from("tests/failure_tests/lexer/lexer1.hfs");
        let assertions = find_assertions(&path, fs::read_to_string(&path).expect("Could not read file."));

        assert_eq!(assertions.len(), 1);
        assert_eq!(
            assertions[0],
            Assertion::Diagnostic(&path, 1, String::from("\"unexpected character\""), DiagnosticAssertionKind::Error)
        );
    }

    #[test]
    fn test_finds_hint_diagnostic() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? HINT \"try removing {{*}}\"".to_string());

        assert_eq!(assertions.len(), 1);
        assert_eq!(
            assertions[0],
            Assertion::Diagnostic(&path, 1, String::from("\"try removing {{*}}\""), DiagnosticAssertionKind::Hint)
        );
    }

    #[test]
    fn test_finds_warning_diagnostic() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? WARNING \"{{*}} is unsupported without {{*}}\"".to_string());

        assert_eq!(assertions.len(), 1);
        assert_eq!(
            assertions[0],
            Assertion::Diagnostic(
                &path,
                1,
                String::from("\"{{*}} is unsupported without {{*}}\""),
                DiagnosticAssertionKind::Warning
            )
        );
    }

    #[test]
    fn test_no_diagnostics() {
        let path = PathBuf::from("tests/compile_tests/operations.hfs");
        let assertions = find_assertions(&path, fs::read_to_string(&path).expect("Could not read file."));
        // 1 for the COMPILE directive
        assert_eq!(assertions.len(), 1);
    }

    #[test]
    fn test_finds_empty_checkfn() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, name, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(name, "test");
        assert!(checks.is_empty());
    }

    #[test]
    fn test_two_checkfns_finds_two_checks() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK FN \"other_test\"".to_string());
        assert_eq!(assertions.len(), 2);
    }
    #[test]
    fn test_two_checkfns_finds_different_checks_inside() {
        let path = PathBuf::new();
        let assertions = find_assertions(
            &path,
            "//? CHECK FN \"test\"\n//? CHECK COUNT 1 \"test\"\n//? CHECK FN \"other_test\"\n//? CHECK \"other_test\"\n"
                .to_string(),
        );
        assert_eq!(assertions.len(), 2);
        let Assertion::CheckFn { name: name1, checks: checks1, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        let Assertion::CheckFn { name: name2, checks: checks2, .. } = &assertions[1] else {
            panic!("expected CheckFn")
        };
        assert_eq!(name1, "test");
        assert_eq!(checks1.len(), 1);
        assert_eq!(name2, "other_test");
        assert_eq!(checks2.len(), 1);
        assert!(matches!(&checks1[0], CheckKind::Count(1, s) if s == "test"));
        assert!(matches!(&checks2[0], CheckKind::Plain(s) if s == "other_test"));
    }

    #[test]
    fn test_no_checkfn_finds_no_checks() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK \"test\"".to_string());
        assert_eq!(assertions.len(), 0);
    }

    #[test]
    fn test_finds_check_plain() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Plain(s) if s == "test"));
    }

    #[test]
    fn test_finds_check_next() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK NEXT \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Next(s) if s == "test"));
    }

    #[test]
    fn test_finds_check_same() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK SAME \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Same(s) if s == "test"));
    }

    #[test]
    fn test_finds_check_count() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK COUNT 5 \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Count(5, s) if s == "test"));
    }

    #[test]
    fn test_finds_check_block() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK BLOCK \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Block(s) if s == "test"));
    }

    #[test]
    fn test_finds_check_not() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? CHECK FN \"test\"\n//? CHECK NOT \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { checks, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(checks.len(), 1);
        assert!(matches!(&checks[0], CheckKind::Not(s) if s == "test"));
    }

    #[test]
    fn test_finds_opt() {
        let path = PathBuf::new();
        let assertions = find_assertions(&path, "//? OPT -O0 -iterative\n//? CHECK FN \"test\"".to_string());
        assert_eq!(assertions.len(), 1);
        let Assertion::CheckFn { pipelines, .. } = &assertions[0] else {
            panic!("expected CheckFn")
        };
        assert_eq!(pipelines.len(), 1);
        assert_eq!(&pipelines[0], "-O0 -iterative");
    }

    #[test]
    fn test_feature_flag_is_stripped_from_message() {
        let (msg, feature) = split_feature_flag("\"some message\" --feature hfs-assert");
        assert_eq!(msg, "\"some message\"");
        assert_eq!(feature, Some("hfs-assert"));
    }

    #[test]
    fn test_feature_flag_inside_message_is_ignored() {
        let (msg, feature) = split_feature_flag("\"use --feature foo\"");
        assert_eq!(msg, "\"use --feature foo\"");
        assert_eq!(feature, None);
    }

    #[test]
    fn test_unmet_feature_becomes_skipped() {
        let path = PathBuf::new();
        let a = find_assertions(&path, "//? ERROR \"x\" --feature hfs-assert".to_string());
        let b = find_assertions(&path, "//? ERROR \"x\" --feature !hfs-assert".to_string());
        let skipped = |v: &Vec<Assertion>| matches!(v[0], Assertion::Skipped(..));
        assert_eq!(skipped(&a) as u8 + skipped(&b) as u8, 1);
    }
}

#[cfg(test)]
mod regex_tests {
    use std::collections::HashMap;

    use crate::hfscheck::hfscheck::HfsRegex;

    #[test]
    fn test_regex_empty_matches_any() {
        let (regex, _) = HfsRegex::parse(String::from(""), &HashMap::new());
        assert!(regex(String::from("any message")));
        assert!(regex(String::from("any message works for this")));
        assert!(regex(String::new()));
    }

    #[test]
    fn test_regex_text_works_fuzzily() {
        let (regex, _) = HfsRegex::parse(String::from("error when stuff"), &HashMap::new());
        assert!(regex(String::from("error when performing stuff")));
        assert!(regex(String::from("error when doing stuff")));
        assert!(regex(String::from("you got an error when stuff")));
        assert!(regex(String::from("error when stuff went wrong")));
        assert!(!regex(String::from("error")));
    }

    #[test]
    fn test_regex_wildcard_matches_as_much_as_necessary() {
        let (regex, _) = HfsRegex::parse(String::from("error when {{*}} stuff"), &HashMap::new());
        assert!(regex(String::from("error when performing stuff")));
        assert!(regex(String::from("error when doing stuff")));
        assert!(!regex(String::from("error when doing things")));
        assert!(regex(String::from("error when stuff")));
    }

    #[test]
    fn test_regex_anychar_matches_a_single_character() {
        let (regex, _) = HfsRegex::parse(String::from("{{.}} error"), &HashMap::new());
        assert!(regex(String::from("a error")));
        assert!(regex(String::from("b error")));
        assert!(!regex(String::from("error")));
    }

    #[test]
    fn test_regex_range_matches_only_in_range() {
        let (regex, _) = HfsRegex::parse(String::from("{{[0-9]}}"), &HashMap::new());
        assert!(regex(String::from("0")));
        assert!(regex(String::from("9")));
        assert!(regex(String::from("5")));
        assert!(!regex(String::from("e")));
    }
    #[test]
    fn test_regex_list_matches_only_members() {
        let (regex, _) = HfsRegex::parse(String::from("{{{a,b,c}}}"), &HashMap::new());
        assert!(regex(String::from("a")));
        assert!(regex(String::from("b")));
        assert!(regex(String::from("c")));
        assert!(!regex(String::from("d")));
    }

    #[test]
    fn test_binding_matches_on_itself() {
        let (regex, _) = HfsRegex::parse(String::from("[[X:{a,b,c}]]"), &HashMap::new());
        assert!(regex(String::from("a")));
        assert!(regex(String::from("b")));
        assert!(regex(String::from("c")));
        assert!(!regex(String::from("d")));
    }

    #[test]
    fn test_binding_matches_on_other_same_line() {
        let (regex, _) = HfsRegex::parse(String::from("[[X:{a,b,c}]][[X]]"), &HashMap::new());
        assert!(regex(String::from("aa")));
        assert!(regex(String::from("ba")));
        assert!(regex(String::from("cb")));
        assert!(!regex(String::from("da")));
    }

    #[test]
    fn test_binding_matches_on_other_diff_line() {
        let (_, bindings) = HfsRegex::parse(String::from("[[X:{a,b,c}]]"), &HashMap::new());
        let (regex, _) = HfsRegex::parse(String::from("[[X]]"), &bindings);
        assert!(regex(String::from("a")));
        assert!(regex(String::from("b")));
        assert!(regex(String::from("c")));
        assert!(!regex(String::from("d")));
    }
}
