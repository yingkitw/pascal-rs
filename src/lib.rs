//! Pascal Compiler - A production-ready optimizing Pascal compiler

pub mod advanced_types;
pub mod ast;
pub mod bench;
pub mod build_system;
pub mod conditional_compile;
pub mod constant_eval;
pub mod debugger;
pub mod deps;
pub mod docgen;
pub mod enhanced_error;
pub mod error;
pub mod error_conversions;
pub mod error_suggestions;
pub mod ffi;
pub mod formatter;
#[cfg(feature = "gui")]
pub mod gui;
pub mod ide;
pub mod incremental;
pub mod interfaces;
pub mod interpreter;
pub mod leak_check;
pub mod lexer;
pub mod loader;
#[cfg(feature = "lsp")]
pub mod lsp_server;
#[cfg(feature = "mcp")]
pub mod mcp_server;
pub mod memory_pool;
pub mod optimized_symbol_table;
pub mod optimizer;
pub mod parallel;
pub mod parser;
#[cfg(feature = "profile")]
pub mod profile;
pub mod reflection;
pub mod repl;
pub mod wasm;

pub mod ppu;
pub mod register_allocator;
pub mod simd;
pub mod symbol_table;
pub mod tokens;
pub mod traits;
pub mod type_checker;
pub mod unit_codegen;
pub mod utils;

// Re-export key types
pub use advanced_types::infer_block_variable_types;
pub use ast::{
    Block, Expr, Expression, ForDirection, FunctionDecl, Literal, Module, ModuleError,
    ModuleResult, Parameter, ProcedureDecl, Program, SimpleType, Statement, Stmt, Type, Unit,
};
pub use conditional_compile::{defines_from_args, preprocess};
pub use constant_eval::{eval_constant, is_constant};
pub use docgen::{DocFormat, generate_docs_from_source};
pub use error::{CompileOptions, CompileResult, CompilerError, ParseError};
pub use error_suggestions::{did_you_mean, suggest_identifier, suggest_similar};
pub use formatter::{format_file, format_string, format_unit_file, needs_formatting};
pub use interpreter::Interpreter;
pub use lexer::Lexer;
pub use loader::ModuleLoader;
#[cfg(feature = "mcp")]
pub use mcp_server::{
    CompileRequest, CompileResponse, McpServer, McpServerBuilder, StatusRequest, StatusResponse,
};
pub use parallel::{ParallelCompiler, ParallelConfig, ProgressTracker};
pub use tokens::Token;
pub use unit_codegen::UnitCodeGenerator;
