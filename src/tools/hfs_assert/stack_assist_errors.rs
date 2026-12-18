use std::path::PathBuf;

use crate::{
    hfs::{
        Span,
        error::{CompileError, DebugInfo, Hint, HintKind, Label, Snippet},
    },
    impl_display_for_error,
};

#[derive(Debug)]
pub enum StackAssistErrorKind {
    NoPostconditionFound,
    AssertionFailed,
}

#[derive(Debug, Clone)]
pub enum StackAssistSpan {
    PostCondition(Span),
    StackOperation(Span),
    RemovalHint(Span),
    ModificationHint(Span, String),
    AdditionHint(Span, String),
    RegularSpan(Span),
}

impl StackAssistSpan {
    fn span(&self) -> Span {
        match self {
            Self::PostCondition(s)
            | Self::StackOperation(s)
            | Self::RemovalHint(s)
            | Self::ModificationHint(s, _)
            | Self::AdditionHint(s, _)
            | Self::RegularSpan(s) => *s,
        }
    }

    fn label_text(&self) -> Option<String> {
        match self {
            Self::ModificationHint(_, t) | Self::AdditionHint(_, t) => Some(t.clone()),
            _ => None,
        }
    }
}

impl StackAssistError {
    fn hint_for(&self, keep: fn(&StackAssistSpan) -> bool, kind: HintKind, singular: &str, plural: &str) -> Option<Hint> {
        let mut items: Vec<(Span, Option<String>)> =
            self.spans.iter().filter(|s| keep(s)).map(|s| (s.span(), s.label_text())).collect();
        if items.is_empty() {
            return None;
        }
        items.sort_by_key(|(s, _)| (s.start.line, s.start.col));

        let message = if items.len() == 1 { singular } else { plural };
        let labels = items.into_iter().map(|(span, message)| Label { span, message }).collect();
        Some(Hint { kind, message: message.to_string(), snippets: vec![Snippet::new(self.path.clone(), labels)] })
    }

}

#[derive(Debug)]
pub struct StackAssistError {
    pub kind: StackAssistErrorKind,
    pub path: PathBuf,
    pub spans: Vec<StackAssistSpan>,
    pub debug_info: DebugInfo,
}

#[macro_export]
macro_rules! stack_assist_error {
    ($kind:expr, $assistant:expr, $span:expr) => {
        Err(Box::new(StackAssistError {
            kind: $kind,
            path: $assistant.diagnostic_info.path.clone(),
            spans: $span,
            debug_info: $crate::hfs::diagnostics::error::DebugInfo {
                compiler_file: file!(),
                compiler_line: line!(),
                compiler_column: column!(),
                internal_dump: String::new(),
            },
        }))
    };
}

impl CompileError for StackAssistError {
    fn message(&self) -> String {
        match self.kind {
            StackAssistErrorKind::NoPostconditionFound => {
                format!("no postcondition found for this stack environment with a precondition")
            },
            StackAssistErrorKind::AssertionFailed => "stack assertion failed".to_string(),
        }
    }

    fn get_debug_info(&self) -> DebugInfo {
        self.debug_info.clone()
    }

    fn snippets(&self) -> Vec<Snippet> {
        let sorted = |pick: fn(&StackAssistSpan) -> Option<Span>| -> Vec<Span> {
            let mut spans: Vec<Span> = self.spans.iter().filter_map(pick).collect();
            spans.sort_by_key(|s| (s.start.line, s.start.col));
            spans
        };

        let post_spans = sorted(|s| match s {
            StackAssistSpan::PostCondition(span) => Some(*span),
            _ => None,
        });
        let op_spans = sorted(|s| match s {
            StackAssistSpan::StackOperation(span) => Some(*span),
            _ => None,
        });

        let to_labels = |spans: Vec<Span>, text: Option<&str>| -> Vec<Label> {
            let last = spans.len().saturating_sub(1);
            spans
                .into_iter()
                .enumerate()
                .map(|(i, span)| Label { span, message: if i == last { text.map(String::from) } else { None } })
                .collect()
        };

        let (post_text, op_text) = match &self.kind {
            StackAssistErrorKind::NoPostconditionFound => (None, None),
            StackAssistErrorKind::AssertionFailed => {
                (Some("postcondition does not hold"), Some("these expressions conflict with the postcondition"))
            },
        };

        [(post_spans, post_text), (op_spans, op_text)]
            .into_iter()
            .filter(|(spans, _)| !spans.is_empty())
            .map(|(spans, text)| Snippet::new(self.path.clone(), to_labels(spans, text)))
            .collect()
    }

    fn get_span(&self) -> Span {
        match self.spans.first() {
            Some(first) => match first {
                StackAssistSpan::PostCondition(span) => *span,
                StackAssistSpan::StackOperation(span) => *span,
                StackAssistSpan::RemovalHint(span) => *span,
                StackAssistSpan::ModificationHint(span, _) => *span,
                StackAssistSpan::AdditionHint(span, _) => *span,
                StackAssistSpan::RegularSpan(span) => *span,
            },
            None => Span::default(),
        }
    }

    fn hints(&self) -> Vec<Hint> {
        [
            self.hint_for(
                |s| matches!(s, StackAssistSpan::RemovalHint(_)),
                HintKind::Removal,
                "try removing this operation",
                "try removing these operations",
            ),
            self.hint_for(
                |s| matches!(s, StackAssistSpan::ModificationHint(_, _)),
                HintKind::Modification,
                "try changing this operation",
                "try changing these operations",
            ),
            self.hint_for(
                |s| matches!(s, StackAssistSpan::AdditionHint(_, _)),
                HintKind::Addition,
                "try adding an operation here",
                "try adding operations here",
            ),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

impl_display_for_error!(StackAssistError);
