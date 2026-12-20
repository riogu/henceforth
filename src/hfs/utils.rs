use std::{any::Any, path::PathBuf, rc::Rc};

use crate::hfs::stack_analyzer_errors::StackAnalyzerWarning;
use crate::hfs::{
    AstArena, File, IrArena, IrLowerer, Lexer, O0, OptPipeline, Parser, Span, StackAnalyzer, Token, UnresolvedAstArena,
    error::{CompileError, DiagnosticInfo},
    get_eof_span,
};
pub fn merge_spans(spans: Vec<Span>) -> Span {
    match spans.first() {
        Some(span) => span.merge(*spans.last().unwrap()),
        None => Span::default(),
    }
}

pub trait Byproduct {
    fn as_any(&self) -> &dyn Any;
}

impl Byproduct for UnresolvedAstArena {
    fn as_any(&self) -> &dyn Any { self }
}
impl Byproduct for AstArena {
    fn as_any(&self) -> &dyn Any { self }
}
impl Byproduct for IrArena {
    fn as_any(&self) -> &dyn Any { self }
}
impl Byproduct for Vec<Token> {
    fn as_any(&self) -> &dyn Any { self }
}
impl Byproduct for () {
    fn as_any(&self) -> &dyn Any { self }
}

#[derive(PartialEq, Clone, Copy)]
pub enum Phase {
    Lexer,
    Parser,
    StackAnalyzer,
    CfgAnalyzer,
    Optimizer,
    Interpreter,
}

pub type Warnings = Vec<Rc<dyn CompileError>>;

pub fn run_until_with_warnings(
    filename: &str,
    phase: Phase,
    opts: Option<Box<dyn OptPipeline>>,
) -> (Result<Rc<dyn Byproduct>, Box<dyn CompileError>>, Warnings) {
    let file = File::new(PathBuf::from(filename));

    let tokens = match Lexer::tokenize(&file) {
        Ok(t) => t,
        Err(e) => return (Err(e), vec![]),
    };
    let diagnostic_info = Rc::new(DiagnosticInfo::new(file.path, get_eof_span(&tokens)));

    let result = run_phases(tokens, phase, opts, &diagnostic_info);
    let warnings = diagnostic_info.warnings.borrow_mut().drain(..).collect();
    (result, warnings)
}

pub fn run_until(
    filename: &str,
    phase: Phase,
    opts: Option<Box<dyn OptPipeline>>,
) -> Result<Rc<dyn Byproduct>, Box<dyn CompileError>> {
    run_until_with_warnings(filename, phase, opts).0
}

fn run_phases(
    tokens: Vec<Token>,
    phase: Phase,
    opts: Option<Box<dyn OptPipeline>>,
    diagnostic_info: &Rc<DiagnosticInfo>,
) -> Result<Rc<dyn Byproduct>, Box<dyn CompileError>> {
    if phase == Phase::Lexer {
        return Ok(Rc::new(tokens));
    }
    let (unresolved_top_level_nodes, unresolved_ast_arena) = Parser::parse_tokens(tokens, diagnostic_info.clone())?;

    if phase == Phase::Parser {
        return Ok(Rc::new(unresolved_ast_arena));
    }

    let (top_level_nodes, ast_arena, _) =
        StackAnalyzer::resolve(unresolved_top_level_nodes, unresolved_ast_arena, diagnostic_info.clone())?;

    if phase == Phase::StackAnalyzer {
        return Ok(Rc::new(ast_arena));
    }

    let (_, mut ir_arena) = IrLowerer::lower_to_mir(top_level_nodes, ast_arena, diagnostic_info.clone())?;

    if phase == Phase::CfgAnalyzer {
        return Ok(Rc::new(ir_arena));
    }

    if let Some(mut opts) = opts {
        OptPipeline::run_iteratively(&mut *opts, &mut ir_arena);
    } else {
        OptPipeline::run_iteratively(&mut O0::new(), &mut ir_arena);
    }

    if phase == Phase::Optimizer {
        return Ok(Rc::new(ir_arena));
    }

    Ok(Rc::new(()))
}
