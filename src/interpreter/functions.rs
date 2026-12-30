//! Function handling for Pascal interpreter

use crate::ast::{Block, FunctionDecl, ProcedureDecl};
use crate::interpreter::value::FastBuildHasher;
use anyhow::Result;
use std::collections::HashMap;
use std::rc::Rc;

/// User-defined function/procedure
#[derive(Debug, Clone)]
pub struct UserFunction {
    params: Vec<(String, bool)>, // (name, is_var)
    body: Block,
    is_function: bool,
    return_type_name: String,
}

impl UserFunction {
    /// Create a new user function
    pub fn new(
        params: Vec<(String, bool)>,
        body: Block,
        is_function: bool,
        return_type_name: String,
    ) -> Self {
        Self {
            params,
            body,
            is_function,
            return_type_name,
        }
    }

    /// Get function parameters
    pub fn params(&self) -> &[(String, bool)] {
        &self.params
    }

    /// Get function body
    pub fn body(&self) -> &Block {
        &self.body
    }

    /// Check if this is a function (vs procedure)
    pub fn is_function(&self) -> bool {
        self.is_function
    }

    /// Get return type name
    pub fn return_type_name(&self) -> &str {
        &self.return_type_name
    }

    /// Validate function parameters
    pub fn validate_params(&self, expected_count: usize) -> Result<()> {
        if self.params.len() != expected_count {
            return Err(anyhow::anyhow!(
                "Expected {} parameters, got {}",
                expected_count,
                self.params.len()
            ));
        }
        Ok(())
    }
}

/// Function registry for user-defined functions and procedures
///
/// Functions are stored as `Rc<UserFunction>` so call sites can hold the
/// function across `&mut self` borrows (scope/runtime mutation during body
/// execution) without deep-cloning the body AST per call — the previous
/// `body().statements.clone()` copied the whole AST on every invocation,
/// which dominated recursive workloads (fib: ~2 clones per call chain step).
#[derive(Default)]
pub struct FunctionRegistry {
    functions: HashMap<String, Rc<UserFunction>, FastBuildHasher>,
}

impl FunctionRegistry {
    /// Create a new function registry
    pub fn new() -> Self {
        Self::default()
    }

    /// Register a user-defined function
    pub fn register_function(&mut self, name: String, function: UserFunction) -> Result<()> {
        if self.functions.contains_key(&name) {
            return Err(anyhow::anyhow!("Function '{}' already defined", name));
        }

        self.functions.insert(name, Rc::new(function));
        Ok(())
    }

    /// Get a user-defined function (cheap `Rc` handle — no body clone)
    pub fn get_function(&self, name: &str) -> Option<Rc<UserFunction>> {
        self.functions.get(name).cloned()
    }

    /// Check if a function exists
    pub fn has_function(&self, name: &str) -> bool {
        self.functions.contains_key(name)
    }

    /// Remove a function
    pub fn remove_function(&mut self, name: &str) -> Option<Rc<UserFunction>> {
        self.functions.remove(name)
    }

    /// Get all function names
    pub fn function_names(&self) -> Vec<String> {
        self.functions.keys().cloned().collect()
    }

    /// Clear all functions
    pub fn clear(&mut self) {
        self.functions.clear();
    }
}

/// Helper to convert AST function declarations to user functions
pub struct FunctionConverter;

impl FunctionConverter {
    /// Convert AST function declaration to user function
    pub fn from_function_decl(decl: &FunctionDecl) -> UserFunction {
        UserFunction::new(
            decl.parameters
                .iter()
                .map(|p| (p.name.clone(), p.is_var))
                .collect(),
            decl.block.clone(),
            true,
            format!("{}", decl.return_type),
        )
    }

    /// Convert AST procedure declaration to user function
    pub fn from_procedure_decl(decl: &ProcedureDecl) -> UserFunction {
        UserFunction::new(
            decl.parameters
                .iter()
                .map(|p| (p.name.clone(), p.is_var))
                .collect(),
            decl.block.clone(),
            false,
            "void".to_string(),
        )
    }

    /// Register all functions and procedures from a block
    pub fn register_from_block(
        registry: &mut FunctionRegistry,
        functions: &[FunctionDecl],
        procedures: &[ProcedureDecl],
    ) -> Result<()> {
        // Standard Pascal two-pass declarations: `function Foo; forward;` has
        // no body and is followed later by the real implementation under the
        // same name. Skip the forward stubs so the implementation registers
        // instead of colliding as a duplicate; a forward with no matching body
        // is rejected afterwards (FPC: "Forward declaration not solved").
        let forward_names: Vec<&str> = functions
            .iter()
            .filter(|f| f.is_forward)
            .map(|f| f.name.as_str())
            .chain(
                procedures
                    .iter()
                    .filter(|p| p.is_forward)
                    .map(|p| p.name.as_str()),
            )
            .collect();

        for func in functions {
            if func.is_forward {
                continue;
            }
            let user_func = Self::from_function_decl(func);
            registry.register_function(func.name.clone(), user_func)?;
        }

        for proc in procedures {
            if proc.is_forward {
                continue;
            }
            let user_func = Self::from_procedure_decl(proc);
            registry.register_function(proc.name.clone(), user_func)?;
        }

        let missing: Vec<&str> = forward_names
            .into_iter()
            .filter(|name| !registry.has_function(name))
            .collect();
        if !missing.is_empty() {
            return Err(anyhow::anyhow!(
                "Forward declaration not solved: {}",
                missing.join(", ")
            ));
        }

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{FieldVisibility, FunctionDecl, Parameter, SimpleType, Type};

    /// Minimal function decl for registry tests (`forward` flag selectable).
    fn func_decl(name: &str, is_forward: bool) -> FunctionDecl {
        FunctionDecl {
            name: name.to_string(),
            parameters: vec![],
            return_type: Type::Simple(SimpleType::Integer),
            block: Block::empty(),
            visibility: FieldVisibility::Public,
            is_external: false,
            external_name: None,
            is_inline: false,
            is_forward,
            is_class_method: false,
            is_virtual: false,
            is_override: false,
            is_overload: false,
        }
    }

    /// Minimal procedure decl for registry tests (`forward` flag selectable).
    fn proc_decl(name: &str, is_forward: bool) -> ProcedureDecl {
        ProcedureDecl {
            name: name.to_string(),
            parameters: vec![],
            block: Block::empty(),
            visibility: FieldVisibility::Public,
            is_external: false,
            external_name: None,
            is_inline: false,
            is_forward,
            is_class_method: false,
            is_virtual: false,
            is_override: false,
            is_overload: false,
        }
    }

    #[test]
    fn test_user_function_creation() {
        let block = Block {
            consts: vec![],
            types: vec![],
            vars: vec![],
            procedures: vec![],
            functions: vec![],
            classes: vec![],
            interfaces: vec![],
            statements: Vec::new(),
        };
        let params = vec![("x".to_string(), false), ("y".to_string(), true)];

        let func = UserFunction::new(params.clone(), block, true, "integer".to_string());

        assert_eq!(func.params(), &params);
        assert!(func.is_function());
        assert_eq!(func.return_type_name(), "integer");
    }

    #[test]
    fn test_function_registry() {
        let mut registry = FunctionRegistry::new();

        let block = Block {
            consts: vec![],
            types: vec![],
            vars: vec![],
            procedures: vec![],
            functions: vec![],
            classes: vec![],
            interfaces: vec![],
            statements: Vec::new(),
        };
        let function = UserFunction::new(
            vec![("x".to_string(), false)],
            block,
            true,
            "integer".to_string(),
        );

        assert!(
            registry
                .register_function("test_func".to_string(), function)
                .is_ok()
        );
        assert!(registry.has_function("test_func"));

        let retrieved = registry.get_function("test_func");
        assert!(retrieved.is_some());
    }

    #[test]
    fn test_function_converter() {
        let params = vec![Parameter {
            name: "x".to_string(),
            param_type: Type::Simple(SimpleType::Integer),
            is_var: false,
            is_const: false,
            is_out: false,
            default_value: None,
        }];

        let block = Block {
            consts: vec![],
            types: vec![],
            vars: vec![],
            procedures: vec![],
            functions: vec![],
            classes: vec![],
            interfaces: vec![],
            statements: Vec::new(),
        };
        let ast_func = FunctionDecl {
            name: "test_func".to_string(),
            parameters: params,
            return_type: Type::Simple(SimpleType::Integer),
            block,
            visibility: FieldVisibility::Public,
            is_external: false,
            external_name: None,
            is_inline: false,
            is_forward: false,
            is_class_method: false,
            is_virtual: false,
            is_override: false,
            is_overload: false,
        };

        let user_func = FunctionConverter::from_function_decl(&ast_func);
        assert_eq!(user_func.return_type_name(), "integer");
    }

    // ===== forward declarations (standard Pascal two-pass routine decls) =====

    #[test]
    fn test_forward_declaration_defers_to_implementation() {
        // `function Foo; forward;` + the real body later with the same name:
        // the forward stub must not register (and must not collide as a
        // duplicate with the implementation).
        let mut registry = FunctionRegistry::new();
        let functions = vec![func_decl("Foo", true), func_decl("Foo", false)];
        let procedures = vec![proc_decl("Bar", true), proc_decl("Bar", false)];
        FunctionConverter::register_from_block(&mut registry, &functions, &procedures)
            .expect("forward + implementation should register cleanly");
        assert!(registry.has_function("Foo"));
        assert!(registry.has_function("Bar"));
    }

    #[test]
    fn test_unresolved_forward_declaration_errors() {
        // FPC/Delphi reject a forward decl with no matching body
        // ("Forward declaration not solved") — match that, erroring eagerly
        // instead of leaving a bodyless stub that silently no-ops at call time.
        let mut registry = FunctionRegistry::new();
        let err =
            FunctionConverter::register_from_block(&mut registry, &[func_decl("Ghost", true)], &[])
                .expect_err("unresolved forward must error");
        assert!(
            err.to_string().contains("Forward declaration not solved"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn test_duplicate_implementation_still_errors() {
        // Two real (non-forward) decls with the same name remain a hard error —
        // the forward skip must not weaken duplicate detection.
        let mut registry = FunctionRegistry::new();
        let err = FunctionConverter::register_from_block(
            &mut registry,
            &[func_decl("Foo", false), func_decl("Foo", false)],
            &[],
        )
        .expect_err("duplicate implementations must still error");
        assert!(
            err.to_string().contains("already defined"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn test_forward_mutual_recursion_computes_results() {
        // End-to-end: mutual recursion through a forward declaration — the
        // classic reason `forward` exists. Value-level assertion pins that the
        // implementation (not the empty forward stub) got registered.
        let src = r#"
            program ForwardDemo;
            var even10, odd7: boolean;
            function IsEven(n: integer): boolean; forward;
            function IsOdd(n: integer): boolean;
            begin
              if n = 0 then
                IsOdd := false
              else
                IsOdd := IsEven(n - 1);
            end;
            function IsEven(n: integer): boolean;
            begin
              if n = 0 then
                IsEven := true
              else
                IsEven := IsOdd(n - 1);
            end;
            begin
              even10 := IsEven(10);
              odd7 := IsOdd(7);
            end.
        "#;
        let mut parser = crate::parser::Parser::new(src);
        let program = parser.parse_program().unwrap();
        let mut interp = crate::interpreter::Interpreter::new(false);
        interp.run_program(&program).unwrap();
        assert_eq!(
            interp.get_variable_value("even10"),
            Some(crate::interpreter::value::Value::Boolean(true))
        );
        assert_eq!(
            interp.get_variable_value("odd7"),
            Some(crate::interpreter::value::Value::Boolean(true))
        );
    }
}
