use std::{fmt::Display, path::PathBuf};

use colored::{ColoredString, Colorize, CustomColor};

use crate::{
    hfs::{
        AstArena, ElaboratedType, Expression, FunctionDeclaration, Identifier, Operation, Span, Statement, TopLevelId, Type,
        VarDeclaration,
        error::{CompileError, DebugInfo, DiagnosticKind, Dumpable, Label, Snippet},
    },
    impl_display_for_error,
};

#[derive(Debug)]
pub enum JumpKeyword {
    Break,
    Continue,
    Return,
}

impl Display for JumpKeyword {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            JumpKeyword::Break => write!(f, "break"),
            JumpKeyword::Continue => write!(f, "continue"),
            JumpKeyword::Return => write!(f, "return"),
        }
    }
}

#[derive(Debug)]
pub enum StackAnalyzerWarningKind {
    FeatureNeeded(String, String),
}

#[derive(Debug)]
pub struct StackAnalyzerWarning {
    pub kind: StackAnalyzerWarningKind,
    pub path: PathBuf,
    pub span: Span,
    pub current_function: Option<String>,
}

#[derive(Debug)]
pub enum StackAnalyzerErrorKind {
    StackUnderflow,
    ExpectedItemOnStack,
    IncorrectNumberReturnValues(usize, usize),
    TypeMismatchReturnValues(String, String),
    TypeMismatch(String, String),
    IncorrectTupleLength(usize, usize),
    IncorrectPointerCount(usize, usize),
    MismatchingStackDepths(i64, i64),
    ExpectedNetZeroStackEffectIfStmt(i64),
    ExpectedNetZeroStackEffectWhileLoop(i64),
    FoundXOutsideWhileLoop(JumpKeyword),
    AssignValueToFunction,
    TooManyDereferences(usize, usize),
    CallVariableAsFunction,
    UseOfUndeclaredIdentifier(String),
    IndexOutOfBounds(i32, i32),
    ArrayLengthMustBeCompileTime(String),
    ArrayLengthMustBeCompileTimeOnParameter,
    ArrayLengthMustBeCompileTimeOnReturnType,
    ArrayLengthMustExistOnVarDeclaration(String),
}

#[derive(Debug)]
pub struct StackAnalyzerError {
    pub kind: StackAnalyzerErrorKind,
    pub path: PathBuf,
    pub span: Span,
    pub debug_info: DebugInfo,
    pub current_function: Option<String>,
}

#[macro_export]
macro_rules! stack_analyzer_error {
    ($kind:expr, $arena:expr, $span:expr) => {
        Err(Box::new(StackAnalyzerError {
            kind: $kind,
            path: $arena.diagnostic_info.path.clone(),
            span: $span,
            debug_info: $crate::hfs::diagnostics::error::DebugInfo {
                compiler_file: file!(),
                compiler_line: line!(),
                compiler_column: column!(),
                internal_dump: StackAnalyzerError::dump_ast($arena),
            },
            current_function: $arena.diagnostic_info.current_function.borrow().clone(),
        }))
    };
}

#[macro_export]
macro_rules! stack_analyzer_warning {
    ($kind:expr, $diag:expr, $span:expr) => {
        $diag.warn(StackAnalyzerWarning {
            kind: $kind,
            path: $diag.path.clone(),
            span: $span,
            current_function: $diag.current_function.borrow().clone(),
        })
    };
}

impl StackAnalyzerError {
    pub fn dump_ast(arena: &AstArena) -> String {
        let functions = arena.functions.iter().map(|func| func.dump(arena).to_string()).collect::<Vec<String>>().join("\n");
        format!("{}", functions)
    }
}

impl_display_for_error!(StackAnalyzerWarning);

impl CompileError for StackAnalyzerWarning {
    fn get_kind(&self) -> DiagnosticKind {
        DiagnosticKind::Warning
    }

    fn get_debug_info(&self) -> DebugInfo {
        DebugInfo::default()
    }

    fn get_span(&self) -> Span {
        self.span
    }

    fn message(&self) -> String {
        match &self.kind {
            StackAnalyzerWarningKind::FeatureNeeded(item, feature) => {
                format!("{} is unsupported without `--features {}`", item, feature)
            },
        }
    }

    fn snippets(&self) -> Vec<Snippet> {
        vec![Snippet::new(
            self.path.clone(),
            vec![Label {
                span: self.span,
                message: match &self.kind {
                    StackAnalyzerWarningKind::FeatureNeeded(_, _) => None,
                },
            }],
        )]
    }

    fn current_function(&self) -> Option<String> {
        self.current_function.clone()
    }
}

impl CompileError for StackAnalyzerError {
    fn message(&self) -> String {
        match &self.kind {
            StackAnalyzerErrorKind::StackUnderflow => String::from("stack underflow"),
            StackAnalyzerErrorKind::ExpectedItemOnStack => String::from("expected item on stack"),
            StackAnalyzerErrorKind::IncorrectNumberReturnValues(expected, actual) => {
                format!("expected {} values on stack for return, found {}", expected, actual)
            },
            StackAnalyzerErrorKind::TypeMismatchReturnValues(expected, actual) => {
                format!("expected {} on stack for return, found {}", expected, actual)
            },
            StackAnalyzerErrorKind::TypeMismatch(expected, actual) => format!("expected {}, found {}", expected, actual),
            StackAnalyzerErrorKind::IncorrectTupleLength(expected, actual) => {
                format!("expected a tuple of size {}, found a tuple of size {}", expected, actual)
            },
            StackAnalyzerErrorKind::IncorrectPointerCount(expected, actual) => {
                format!("expected a pointer count of {}, found a pointer count of {}", expected, actual)
            },
            StackAnalyzerErrorKind::MismatchingStackDepths(expected, actual) => {
                format!("expected a stack depth of {}, found a stack depth of {}", expected, actual)
            },
            StackAnalyzerErrorKind::ExpectedNetZeroStackEffectIfStmt(found) => {
                format!("expected a net-zero stack effect on all branches, found a stack depth difference of {}", found)
            },

            StackAnalyzerErrorKind::ExpectedNetZeroStackEffectWhileLoop(found) => {
                format!("expected while loop to maintain a net-zero stack effect, found a stack depth difference of {}", found)
            },
            StackAnalyzerErrorKind::FoundXOutsideWhileLoop(jump_keyword) => {
                format!("found {} outside while loop", jump_keyword)
            },
            StackAnalyzerErrorKind::AssignValueToFunction => format!("cannot assign value to a function"),
            StackAnalyzerErrorKind::TooManyDereferences(actual, _) => {
                format!("cannot dereference {} times", actual)
            },
            StackAnalyzerErrorKind::CallVariableAsFunction => format!("cannot call variable as a function"),
            StackAnalyzerErrorKind::UseOfUndeclaredIdentifier(name) => {
                format!("use of undeclared identifier '{}'", name)
            },
            StackAnalyzerErrorKind::IndexOutOfBounds(idx, len) => {
                format!("index {} is out of bounds for array of length {}", idx, len)
            },
            StackAnalyzerErrorKind::ArrayLengthMustBeCompileTime(name) => {
                format!("found runtime value on length expression for '{}'", name)
            },
            StackAnalyzerErrorKind::ArrayLengthMustBeCompileTimeOnParameter => {
                format!("found runtime value on length expression for parameter")
            },
            StackAnalyzerErrorKind::ArrayLengthMustBeCompileTimeOnReturnType => {
                format!("found runtime value on length expression for return type")
            },
            StackAnalyzerErrorKind::ArrayLengthMustExistOnVarDeclaration(actual) => {
                format!("array variable must have a known length, found {}", actual)
            },
        }
    }

    fn snippets(&self) -> Vec<Snippet> {
        vec![Snippet::new(
            self.path.clone(),
            vec![Label {
                span: self.span,
                message: match &self.kind {
                    StackAnalyzerErrorKind::StackUnderflow => Some("stack underflow occured here".into()),
                    StackAnalyzerErrorKind::TypeMismatch(_, actual) => Some(format!("found {}", actual)),
                    StackAnalyzerErrorKind::FoundXOutsideWhileLoop(x) => Some(format!("found {}", x)),
                    StackAnalyzerErrorKind::UseOfUndeclaredIdentifier(_) => Some("undeclared identifier".into()),
                    StackAnalyzerErrorKind::IndexOutOfBounds(..) => Some("out of bounds".into()),
                    StackAnalyzerErrorKind::TooManyDereferences(_, max) => {
                        Some(format!("type only has {} levels of indirection", max))
                    },
                    _ => None,
                },
            }],
        )]
    }

    fn get_debug_info(&self) -> DebugInfo {
        self.debug_info.clone()
    }
    fn current_function(&self) -> Option<String> {
        self.current_function.clone()
    }

    fn get_span(&self) -> Span {
        self.span
    }
}

impl_display_for_error!(StackAnalyzerError);

fn indent(s: &ColoredString) -> ColoredString {
    ColoredString::from(s.trim_start_matches('\n').replace('\n', "\n\t"))
}

fn indent_list(items: &[ColoredString]) -> ColoredString {
    ColoredString::from(items.iter().map(|s| format!("\t{}", indent(s))).collect::<Vec<String>>().join(",\n"))
}

impl Dumpable for FunctionDeclaration {
    type Arena = AstArena;
    fn dump(&self, arena: &AstArena) -> ColoredString {
        let items: Vec<ColoredString> = self.parameter_exprs.iter().map(|expr| arena.get_expr(*expr).dump(arena)).collect();
        ColoredString::from(format!(
            "{}\n\t{} {}\n\t{} {}\n\t{} {}\n\t{}\n\t{}\n\t{}\n\t{}",
            format!("Function {}:", self.name).bold().red(),
            "Parameter type:".blue(),
            indent(&arena.get_type(self.param_type).dump_resolved(arena)).yellow(),
            "Return type:".blue(),
            indent(&arena.get_type(self.return_type).dump_resolved(arena)).yellow(),
            "Body:".blue(),
            match self.body {
                Some(body) if body.0 < arena.stmts.len() => indent(&arena.get_stmt(body).dump(arena)),
                Some(_) => indent(&format!("Body Unresolved").yellow()),
                None => ColoredString::from("extern (no body)"),
            },
            "Parameter Exprs:".blue(),
            "[".custom_color(CustomColor::new(129, 137, 150)),
            indent_list(&items),
            "]".custom_color(CustomColor::new(129, 137, 150))
        ))
    }
}

impl Dumpable for VarDeclaration {
    type Arena = AstArena;
    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        ColoredString::from(format!(
            "{}\n\t{} {}",
            format!("Variable {}:", self.name).bold().red(),
            "Type:".blue(),
            indent(&arena.get_type(self.hfs_type).dump_resolved(arena)).yellow()
        ))
    }
}

impl Dumpable for Operation {
    type Arena = AstArena;

    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        let op = match self {
            Operation::Add(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Add".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Sub(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Sub".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Mul(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Mul".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Div(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Div".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Mod(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Mod".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Or(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Or".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::And(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "And".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Equal(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Equal".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::NotEqual(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "NotEqual".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Less(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Less".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::LessEqual(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "LessEqual".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Greater(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "Greater".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::GreaterEqual(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "GreaterEqual".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Not(x) => ColoredString::from(format!(
                "{}{}{}{}",
                "Not".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::AddressOf(x) => ColoredString::from(format!(
                "{}{}{}{}",
                "AdressOf".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::Dereference(x) => ColoredString::from(format!(
                "{}{}{}{}",
                "Dereference".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
            Operation::ArrayAccess(x, y) => ColoredString::from(format!(
                "{}{}{}{}{}{}",
                "ArrayAccess".yellow(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*x).dump(arena),
                ", ".custom_color(CustomColor::new(129, 137, 150)),
                arena.get_expr(*y).dump(arena),
                ")".custom_color(CustomColor::new(129, 137, 150))
            )),
        };
        op
    }
}

impl Dumpable for Identifier {
    type Arena = AstArena;

    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        match self {
            Identifier::GlobalVar(var_id) => ColoredString::from(format!(
                "{} {}{}{}",
                format!("{}", arena.get_var(*var_id).name).green(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                "Global Variable".yellow(),
                ")".custom_color(CustomColor::new(129, 137, 150)),
            )),
            Identifier::Variable(var_id) => ColoredString::from(format!(
                "{} {}{}{}",
                format!("{}", arena.get_var(*var_id).name).green(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                "Variable".yellow(),
                ")".custom_color(CustomColor::new(129, 137, 150)),
            )),

            Identifier::Function(func_id) => ColoredString::from(format!(
                "{} {}{}{}",
                format!("{}", arena.get_func(*func_id).name).green(),
                "(".custom_color(CustomColor::new(129, 137, 150)),
                "Variable".yellow(),
                ")".custom_color(CustomColor::new(129, 137, 150)),
            )),
        }
    }
}

impl Dumpable for Expression {
    type Arena = AstArena;

    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        match self {
            Expression::Operation(operation) => {
                ColoredString::from(format!("{}\n\t{}", "Operation:".red().bold(), indent(&operation.dump(arena)).yellow()))
            },
            Expression::Identifier(name) => ColoredString::from(format!(
                "{} {}",
                "Identifier".red().bold(),
                format!(
                    "{}{}{}",
                    "(".custom_color(CustomColor::new(129, 137, 150)),
                    name.dump(arena),
                    ")".custom_color(CustomColor::new(129, 137, 150)),
                )
            )),
            Expression::Literal(literal) => {
                ColoredString::from(format!("{} {}", "Literal: ".red().bold(), format!("{}", literal).green()))
            },
            Expression::Tuple { expressions } => {
                let items: Vec<ColoredString> = expressions.iter().map(|expr| arena.get_expr(*expr).dump(arena)).collect();
                ColoredString::from(format!(
                    "{}\n\t{}\n{}\n\t{}",
                    "Tuple:".red(),
                    "[".custom_color(CustomColor::new(129, 137, 150)),
                    indent_list(&items),
                    "]".custom_color(CustomColor::new(129, 137, 150))
                ))
            },
            Expression::ArrayLiteral { elements } => {
                let items: Vec<ColoredString> = elements.iter().map(|expr| arena.get_expr(*expr).dump(arena)).collect();
                ColoredString::from(format!(
                    "{}\n\t{}\n{}\n\t{}",
                    "ArrayLiteral:".red(),
                    "[".custom_color(CustomColor::new(129, 137, 150)),
                    indent_list(&items),
                    "]".custom_color(CustomColor::new(129, 137, 150))
                ))
            },
            Expression::Parameter { index, type_id } => ColoredString::from(format!(
                "{}\n\t{} {}\n\t{} {}",
                "Parameter:".red().bold(),
                "Index:".blue(),
                format!("{}", index).green(),
                "Type:".blue(),
                arena.get_type(*type_id).dump_resolved(arena).yellow()
            )),
            Expression::ReturnValue(type_id) => ColoredString::from(format!(
                "{}\n\t{} {}",
                "Return Value:".red().bold(),
                "Type:".blue(),
                arena.get_type(*type_id).dump_resolved(arena).yellow()
            )),
        }
    }
}

impl Dumpable for TopLevelId {
    type Arena = AstArena;

    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        match self {
            TopLevelId::VariableDecl(unresolved_var_id) => arena.get_var(*unresolved_var_id).dump(arena),
            TopLevelId::FunctionDecl(unresolved_func_id) => arena.get_func(*unresolved_func_id).dump(arena),
            TopLevelId::Statement(unresolved_stmt_id) => arena.get_stmt(*unresolved_stmt_id).dump(arena),
        }
    }
}

impl Dumpable for Statement {
    type Arena = AstArena;

    fn dump(&self, arena: &Self::Arena) -> ColoredString {
        match self {
            Statement::ElseIf { condition: cond_stack_block, body, else_stmt } => ColoredString::from(format!(
                "\n{}\n\t{} {}\n\t{} {}{}",
                "Else-If Statement:".red().bold(),
                "Condition:".blue(),
                cond_stack_block
                    .iter()
                    .map(|stmt| indent(&arena.get_stmt(*stmt).dump(arena)).to_string())
                    .collect::<Vec<_>>()
                    .join("\n"),
                "Body:".blue(),
                indent(&arena.get_stmt(*body).dump(arena)),
                match else_stmt {
                    Some(stmt) => format!("\n\t{} {}", "Next Branch:".blue(), indent(&arena.get_stmt(*stmt).dump(arena))),
                    None => format!(""),
                }
            )),
            Statement::Else(unresolved_stmt_id) => ColoredString::from(format!(
                "\n{}\n\t{} {}",
                "Else Statement:".red().bold(),
                "Body:".blue(),
                indent(&arena.get_stmt(*unresolved_stmt_id).dump(arena)),
            )),
            Statement::If { condition: cond_stack_block, body, else_stmt } => ColoredString::from(format!(
                "\n{}\n\t{} {}\n\t{} {}{}",
                "If Statement:".red().bold(),
                "Condition:".blue(),
                cond_stack_block
                    .iter()
                    .map(|stmt| indent(&arena.get_stmt(*stmt).dump(arena)).to_string())
                    .collect::<Vec<_>>()
                    .join("\n"),
                "Body:".blue(),
                indent(&arena.get_stmt(*body).dump(arena)),
                match else_stmt {
                    Some(stmt) => format!("\n\t{} {}", "Next Branch:".blue(), indent(&arena.get_stmt(*stmt).dump(arena))),
                    None => format!(""),
                }
            )),
            Statement::While { cond, body } => ColoredString::from(format!(
                "\n{}\n\t{} {}\n\t{} {}",
                "While Loop:".red().bold(),
                "Condition:".blue(),
                cond.iter().map(|stmt| indent(&arena.get_stmt(*stmt).dump(arena)).to_string()).collect::<Vec<_>>().join("\n"),
                "Body:".blue(),
                indent(&arena.get_stmt(*body).dump(arena)),
            )),
            Statement::StackBlock { expr_ids: unresolved_expr_ids, consumed_count: _ } => {
                let items: Vec<ColoredString> = unresolved_expr_ids.iter().map(|id| arena.get_expr(*id).dump(arena)).collect();
                ColoredString::from(format!(
                    "\n{}\n\t{}\n\t{}\n\t{}\n\t{}",
                    "Stack Block:".red().bold(),
                    "Expressions:".blue(),
                    "[".custom_color(CustomColor::new(129, 137, 150)),
                    indent_list(&items),
                    "]".custom_color(CustomColor::new(129, 137, 150)),
                ))
            },
            Statement::BlockScope(unresolved_top_level_ids, scope_kind) => {
                let items: Vec<ColoredString> = unresolved_top_level_ids.iter().map(|id| id.dump(arena)).collect();
                ColoredString::from(format!(
                    "\n{} {}:\n\t{}\n\t{}\n\t{}",
                    "Block Scope".red().bold(),
                    format!("({:?})", scope_kind).yellow(),
                    "[".custom_color(CustomColor::new(129, 137, 150)),
                    indent_list(&items),
                    "]".custom_color(CustomColor::new(129, 137, 150)),
                ))
            },
            Statement::Return => "Return".red().bold(),
            Statement::Break => "Break".red().bold(),
            Statement::Continue => "Continue".red().bold(),
            Statement::Empty => format!("Empty").red().bold(),
            Statement::Assignment { identifier, is_move, deref_count } => ColoredString::from(format!(
                "\n{}\n\t{} {}\n\t{} {}\n\t{} {}",
                "Assignment:".red().bold(),
                "Identifier:".blue(),
                indent(&identifier.dump(arena)),
                "Is Move:".blue(),
                format!("{}", is_move).green(),
                "Deref Count:".blue(),
                format!("{}", deref_count).green(),
            )),
            Statement::FunctionCall { is_move, arg_count, func_id, return_values } => {
                let items: Vec<ColoredString> = return_values.iter().map(|id| arena.get_expr(*id).dump(arena)).collect();
                ColoredString::from(format!(
                    "\n{}\n\t{} {}\n\t{} {}\n\t{} {}\n\t{}\n\t{}\n\t{}\n\t{}",
                    "Function Call:".red().bold(),
                    "Identifier:".blue(),
                    indent(&format!("{}", arena.get_func(*func_id).name).green()),
                    "Is Move:".blue(),
                    format!("{}", is_move).green(),
                    "Arg Count:".blue(),
                    format!("{}", arg_count).green(),
                    "Return Values:".blue(),
                    "[".custom_color(CustomColor::new(129, 137, 150)),
                    indent_list(&items),
                    "]".custom_color(CustomColor::new(129, 137, 150)),
                ))
            },
            Statement::ArrayAssignment { position, identifier, is_move, deref_count } => ColoredString::from(format!(
                "\n{}\n\t{} {}\n\t{} {}\n\t{} {}\n\t{} {}",
                "Array Assignment:".red().bold(),
                "Identifier:".blue(),
                indent(&identifier.dump(arena)),
                "Position:".blue(),
                indent(&arena.get_expr(*position).dump(arena)),
                "Is Move:".blue(),
                format!("{}", is_move).green(),
                "Deref Count:".blue(),
                format!("{}", deref_count).green(),
            )),
        }
    }
}

impl ElaboratedType {
    fn dump_resolved(&self, arena: &AstArena) -> ColoredString {
        ColoredString::from(format!("{}", self.get_repr(arena)))
    }
}
