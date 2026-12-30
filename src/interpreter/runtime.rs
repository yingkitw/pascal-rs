//! Runtime environment for Pascal interpreter

use crate::interpreter::{value::Scope, value::Value};
use anyhow::Result;

/// Runtime environment that manages execution state
pub struct RuntimeEnvironment {
    scopes: Vec<Scope>,
    /// Retired scopes kept (cleared, capacity retained) for reuse — function
    /// calls enter/exit scopes millions of times in recursive workloads, and
    /// dropping the `HashMap` each time costs an alloc/free pair per call.
    spare_scopes: Vec<Scope>,
    current_line: usize,
    current_column: usize,
    verbose: bool,
}

impl RuntimeEnvironment {
    /// Create a new runtime environment
    pub fn new(verbose: bool) -> Self {
        let mut global = Scope::new();
        // Pre-define some common constants
        global.insert("maxint".to_string(), Value::Integer(i64::MAX));
        global.insert("true".to_string(), Value::Boolean(true));
        global.insert("false".to_string(), Value::Boolean(false));

        Self {
            scopes: vec![global],
            spare_scopes: Vec::new(),
            current_line: 1,
            current_column: 1,
            verbose,
        }
    }

    /// Get the current (innermost) scope
    pub fn current_scope(&self) -> &Scope {
        self.scopes
            .last()
            .expect("Scope stack should never be empty")
    }

    /// Get a variable value for testing purposes
    pub fn get_variable_value(&self, name: &str) -> Option<Value> {
        let key = super::value::lower_key(name);
        for scope in self.scopes.iter().rev() {
            if let Some(val) = scope.get(key.as_ref()) {
                return Some(val.clone());
            }
        }
        None
    }

    /// Non-cloning membership check (for "is this variable declared?" probes
    /// that would otherwise pay a full `Value` clone per call).
    pub fn has_variable(&self, name: &str) -> bool {
        let key = super::value::lower_key(name);
        self.scopes
            .iter()
            .rev()
            .any(|scope| scope.contains_key(key.as_ref()))
    }

    /// Number of active scopes (for leak analysis)
    pub fn scope_count(&self) -> usize {
        self.scopes.len()
    }

    /// True when the nearest binding of `name` is a closure — or false
    /// immediately when no live scope holds any closure (the common case,
    /// so `call_function`'s per-call probe costs a scan of scope counts
    /// instead of a hash-lookup walk).
    pub fn binding_is_closure(&self, name: &str) -> bool {
        if !self.scopes.iter().any(|s| s.has_closures()) {
            return false;
        }
        let key = super::value::lower_key(name);
        for scope in self.scopes.iter().rev() {
            if let Some(val) = scope.get(key.as_ref()) {
                return matches!(val, Value::Closure { .. });
            }
        }
        false
    }

    /// All variables across all scopes (name, value)
    pub fn all_scope_variables(&self) -> Vec<(String, Value)> {
        let mut out = Vec::new();
        for scope in &self.scopes {
            for (name, val) in scope.iter() {
                out.push((name.clone(), val.clone()));
            }
        }
        out
    }

    /// Enter a new scope (e.g., for block statements)
    pub fn enter_scope(&mut self) {
        self.scopes
            .push(self.spare_scopes.pop().unwrap_or_else(Scope::new));
    }

    /// Exit the current scope
    pub fn exit_scope(&mut self) {
        if self.scopes.len() > 1 {
            let mut scope = self.scopes.pop().expect("scope stack underflow");
            scope.clear();
            self.spare_scopes.push(scope);
        }
    }

    /// Declare a single variable with a given initial value
    pub fn declare_variable(&mut self, name: &str, value: Value) -> Result<()> {
        let key = super::value::lower_key(name);
        let scope = self
            .scopes
            .last_mut()
            .ok_or_else(|| anyhow::anyhow!("No scope available for variable declaration"))?;
        if scope.contains_key(key.as_ref()) {
            return Err(anyhow::anyhow!("Variable '{}' already declared", name));
        }
        scope.insert(key.into_owned(), value);
        Ok(())
    }

    /// Declare variables in the current scope (legacy, initializes to Nil)
    pub fn declare_variables(&mut self, variables: &[&str]) -> Result<()> {
        for var_name in variables {
            self.declare_variable(var_name, Value::Nil)?;
        }
        Ok(())
    }

    /// Update current source location (for debugging)
    pub fn set_location(&mut self, line: usize, column: usize) {
        self.current_line = line;
        self.current_column = column;
    }

    /// Get current location
    pub fn get_location(&self) -> (usize, usize) {
        (self.current_line, self.current_column)
    }

    /// Enable/disable verbose logging
    pub fn set_verbose(&mut self, verbose: bool) {
        self.verbose = verbose;
    }

    /// Check if verbose mode is enabled
    pub fn is_verbose(&self) -> bool {
        self.verbose
    }

    /// Set a variable value in the current scope
    pub fn set_variable(&mut self, name: &str, value: Value) {
        let key = super::value::lower_key(name);
        if let Some(scope) = self.scopes.last_mut() {
            // Replace in place when the binding exists — the steady-state
            // assignment path (`x := ...` in a loop) then performs no heap
            // allocation at all; only a first-ever insert materializes a key.
            scope.set(key, value);
        }
    }

    /// Set a nested element in an array or string variable by name and index path
    pub fn set_nested_element(&mut self, name: &str, indices: &[i64], value: Value) -> Result<()> {
        let key = super::value::lower_key(name);
        for scope in self.scopes.iter_mut().rev() {
            if let Some(existing) = scope.get_mut(key.as_ref()) {
                Self::set_element_at(existing, indices, value)?;
                return Ok(());
            }
        }
        Err(anyhow::anyhow!("Undefined variable: {}", name))
    }

    pub(crate) fn set_element_at(val: &mut Value, indices: &[i64], value: Value) -> Result<()> {
        if indices.is_empty() {
            *val = value;
            return Ok(());
        }
        match val {
            Value::Array {
                elements,
                lower_bound,
            } => {
                let adjusted = (indices[0] - *lower_bound) as usize;
                if adjusted >= elements.len() {
                    return Err(anyhow::anyhow!(
                        "Array index out of bounds: index {} (bounds: {}..{})",
                        indices[0],
                        *lower_bound,
                        *lower_bound + elements.len() as i64 - 1
                    ));
                }
                Self::set_element_at(&mut elements[adjusted], &indices[1..], value)
            }
            Value::String(s) => {
                if indices.len() > 1 {
                    return Err(anyhow::anyhow!("Strings only support single index"));
                }
                if let Value::Char(c) = value {
                    let idx = (indices[0] - 1) as usize; // Pascal strings are 1-indexed
                    if idx >= s.len() {
                        return Err(anyhow::anyhow!(
                            "String index out of bounds: {} (length: {})",
                            indices[0],
                            s.len()
                        ));
                    }
                    s.replace_range(idx..idx + 1, &c.to_string());
                    Ok(())
                } else {
                    Err(anyhow::anyhow!(
                        "Can only assign char to string index, got {:?}",
                        value
                    ))
                }
            }
            _ => Err(anyhow::anyhow!("Cannot index into value of type {:?}", val)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_scope_management() {
        let mut runtime = RuntimeEnvironment::new(false);

        // Test initial global scope
        assert_eq!(runtime.scopes.len(), 1);

        // Test entering scope
        runtime.enter_scope();
        assert_eq!(runtime.scopes.len(), 2);

        // Test exiting scope
        runtime.exit_scope();
        assert_eq!(runtime.scopes.len(), 1);
    }

    #[test]
    fn test_variable_declaration() {
        let mut runtime = RuntimeEnvironment::new(false);

        let vars = ["x", "y", "z"];
        runtime.declare_variables(&vars).unwrap();

        assert!(runtime.get_variable_value("x").is_some());
        assert!(runtime.get_variable_value("y").is_some());
        assert!(runtime.get_variable_value("z").is_some());
    }
}
