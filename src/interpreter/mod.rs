//! Tree-walking interpreter for Pascal programs
//!
//! Executes Pascal AST directly without compilation.
//! Uses modular structure with separate runtime, scoping, function, and builtin modules.

mod value;
pub use value::*;

mod runtime;
pub use runtime::*;

mod scoping;
pub use scoping::*;

mod functions;
pub use functions::*;

mod builtins;
pub use builtins::*;

mod calls;
mod eval;
mod exec;
mod ops;
mod registry;

use crate::advanced_types::{
    GenericTypeDefinition, OperatorOverload, OperatorRegistry, OverloadableOperator,
};
use crate::ast::{
    Block, ClassDecl, Expr, ForDirection, Literal, MethodDecl, MethodSpecifier, Program,
    PropertyDecl, SimpleType, Stmt, Type,
};
use anyhow::Result;
use std::collections::HashMap;
use std::collections::HashSet;

/// Callback invoked before a user procedure/function when debugging (name -> should break)
pub type DebugBreakpointCheck = Box<dyn FnMut(&str) -> bool>;

/// Callback invoked when a breakpoint is hit (can show REPL, inspect state)
pub type DebugBreakpointHandler = Box<dyn FnMut(&mut Interpreter)>;

/// Pascal interpreter using modular architecture
pub struct Interpreter {
    runtime: RuntimeEnvironment,
    scope_manager: ScopeManager,
    functions: FunctionRegistry,
    classes: HashMap<String, ClassDecl>,
    generic_types: HashMap<String, GenericTypeDefinition>,
    /// Named type declarations (lowercased name → definition). Used to resolve
    /// `Type::Alias` values whose parser-stamped target is a dummy (`var p: TPoint`)
    /// and to look up record method signatures for record-method dispatch.
    types: HashMap<String, Type>,
    /// Lowercased type name → canonical declared spelling. Stamps record
    /// `type_name`s (and thus operator-overload keys) with the declaration's
    /// spelling so case-insensitive Pascal identifiers still match.
    type_names: HashMap<String, String>,
    interface_registry: crate::interfaces::InterfaceRegistry,
    string_pool: crate::memory_pool::StringPool,
    builtins: BuiltinRegistry,
    ffi: crate::ffi::FfiRegistry,
    /// Heap-allocated slots referenced by `Value::Pointer(id)`.
    heap: HashMap<usize, Value>,
    /// Next free heap slot id.
    next_heap_id: usize,
    /// Registered operator overloads (keyed by operator + operand types).
    operator_registry: OperatorRegistry,
    /// Stack of receiver objects for active method invocations (innermost last).
    /// Unqualified field reads/writes inside a method body resolve against the top.
    method_self: Vec<Value>,
    /// Stack of `(declaring_class, method_name)` for active method invocations,
    /// used to resolve `inherited` calls against the parent of the declaring class.
    method_context: Vec<(String, String)>,
    /// Unit loader backing `uses` resolution (search paths + PPU/source cache).
    loader: crate::loader::ModuleLoader,
    /// Lowercased names of units already loaded this run — cycle guard for
    /// recursive `uses` and duplicate-load protection.
    loaded_units: HashSet<String>,
    pub debug_breakpoint_check: Option<DebugBreakpointCheck>,
    pub debug_breakpoint_handler: Option<DebugBreakpointHandler>,
}

impl Interpreter {
    /// Create a new interpreter
    pub fn new(verbose: bool) -> Self {
        Self {
            runtime: RuntimeEnvironment::new(verbose),
            scope_manager: ScopeManager::new(verbose),
            functions: FunctionRegistry::new(),
            classes: HashMap::new(),
            generic_types: HashMap::new(),
            types: HashMap::new(),
            type_names: HashMap::new(),
            interface_registry: crate::interfaces::InterfaceRegistry::new(),
            string_pool: crate::memory_pool::StringPool::new(),
            builtins: create_default_registry(),
            ffi: crate::ffi::create_default_ffi_registry(),
            heap: HashMap::new(),
            next_heap_id: 0,
            operator_registry: OperatorRegistry::new(),
            method_self: Vec::new(),
            method_context: Vec::new(),
            debug_breakpoint_check: None,
            debug_breakpoint_handler: None,
            loader: crate::loader::ModuleLoader::new(),
            loaded_units: HashSet::new(),
        }
    }

    /// Add a directory to the unit search path used by `uses` resolution
    /// (call with the program file's directory before `run_program`).
    pub fn add_unit_search_path<P: AsRef<std::path::Path>>(&mut self, path: P) {
        self.loader.add_search_path(path);
    }

    /// Allocate a new heap slot initialized to `value`, returning its pointer id.
    /// Get the current scope for testing purposes
    pub fn current_scope(&self) -> &Scope {
        self.runtime.current_scope()
    }

    /// Get a variable value for testing purposes
    /// Get a variable value for testing purposes
    pub fn get_variable_value(&self, name: &str) -> Option<Value> {
        self.runtime.get_variable_value(name)
    }

    /// Number of active scopes (for leak analysis)
    /// Number of active scopes (for leak analysis)
    pub fn scope_count(&self) -> usize {
        self.runtime.scope_count()
    }

    /// All variables across all scopes
    /// All variables across all scopes
    pub fn all_scope_variables(&self) -> Vec<(String, Value)> {
        self.runtime.all_scope_variables()
    }

    /// Load uses clause units (simplified implementation)
    /// Enable debug mode
    pub fn set_debug_mode(&mut self, debug: bool) {
        self.runtime.set_verbose(debug);
        self.scope_manager.set_debug_mode(debug);
    }

    /// Set debug breakpoint callback
    /// Set debug breakpoint callback
    pub fn set_debug_breakpoint_check(&mut self, callback: DebugBreakpointCheck) {
        self.debug_breakpoint_check = Some(callback);
    }

    /// Set debug breakpoint handler
    /// Set debug breakpoint handler
    pub fn set_debug_breakpoint_handler(&mut self, handler: DebugBreakpointHandler) {
        self.debug_breakpoint_handler = Some(handler);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{Block, Expr, FieldVisibility, Literal, Statement};

    #[test]
    fn test_interpreter_creation() {
        let interp = Interpreter::new(false);
        assert!(!interp.runtime.is_verbose());
    }

    #[test]
    fn test_variable_declaration() {
        let mut interp = Interpreter::new(false);

        let block = Block {
            consts: vec![],
            types: vec![],
            vars: vec![crate::ast::VariableDecl {
                name: "x".to_string(),
                variable_type: crate::ast::Type::Simple(crate::ast::SimpleType::Integer),
                initial_value: None,
                visibility: FieldVisibility::Public,
                is_absolute: false,
                absolute_address: None,
            }],
            procedures: vec![],
            functions: vec![],
            classes: vec![],
            interfaces: vec![],
            statements: vec![],
        };

        interp.declare_block_vars(&block).unwrap();
        assert_eq!(interp.get_variable_value("x"), Some(Value::Integer(0)));
    }

    #[test]
    fn test_arithmetic_operations() {
        let mut interp = Interpreter::new(false);
        let a = Expr::Literal(Literal::Integer(2));
        let b = Expr::Literal(Literal::Integer(3));
        let expr = Expr::BinaryOp {
            operator: "+".to_string(),
            left: Box::new(a),
            right: Box::new(b),
        };
        assert_eq!(interp.eval_expr(&expr).unwrap(), Value::Integer(5));
    }

    #[test]
    fn test_variable_assignment() {
        let mut interp = Interpreter::new(false);

        let assignment = Statement::Assignment {
            target: Expr::Variable("x".to_string()),
            value: Expr::Literal(Literal::Integer(42)),
        };

        interp.execute_stmt(&assignment).unwrap();
        assert_eq!(interp.get_variable_value("x"), Some(Value::Integer(42)));
    }

    #[test]
    fn test_field_write_through_receiver_method() {
        // Regression (2026-12-28): `b.Caption := c` inside a method must write
        // through the method_self receiver (reads always did; writes used to
        // fail with "Undefined variable: b" or land on a bogus top-level field).
        let src = r#"
program T;
type
  TButton = class
    Caption: string;
    constructor Create;
    begin
      Caption := 'init';
    end;
  end;
  TForm = class
    b: TButton;
    constructor Create;
    begin
      b := TButton.Create;
      SetCap('OK');
    end;
    procedure SetCap(c: string);
    begin
      b.Caption := c;
    end;
    function GetCap: string;
    begin
      GetCap := b.Caption;
    end;
  end;
var
  f: TForm;
begin
  f := TForm.Create;
  writeln(f.GetCap);
end.
"#;
        let mut parser = crate::parser::Parser::new(src);
        let program = parser.parse_program().expect("probe program must parse");
        assert!(
            parser.errors().is_empty(),
            "recovered: {:?}",
            parser.errors()
        );
        let mut interp = Interpreter::new(false);
        interp.run_program(&program).expect("must run");
        match interp.get_variable_value("f") {
            Some(Value::Object { fields, .. }) => match fields.get("b") {
                Some(Value::Object { fields: bf, .. }) => assert_eq!(
                    bf.get("caption"),
                    Some(&Value::String("OK".to_string())),
                    "receiver write-back must propagate through the call chain"
                ),
                other => panic!("expected TButton instance, got {:?}", other),
            },
            other => panic!("expected TForm instance, got {:?}", other),
        }
    }
}
