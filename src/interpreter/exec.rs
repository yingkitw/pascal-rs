//! Program/statement execution (Interpreter impl).

use super::*;

impl Interpreter {
    /// Execute a program
    pub fn run_program(&mut self, program: &Program) -> Result<()> {
        if self.runtime.is_verbose() {
            eprintln!("[interpreter] Running program '{}'", program.name);
        }

        // Load uses clause units
        self.load_uses_clause(&program.uses)?;

        // Register type declarations (enums)
        self.register_block_types(&program.block)?;

        // Register classes (before vars so generic constraints can resolve them)
        self.register_block_classes(&program.block)?;

        // Declare variables
        self.declare_block_vars(&program.block)?;

        // Register functions
        self.register_block_functions(&program.block)?;

        // Execute statements
        for stmt in &program.block.statements {
            self.execute_stmt(stmt)?;
        }

        Ok(())
    }

    /// Execute a statement
    /// Execute a statement
    pub fn execute_stmt(&mut self, stmt: &Stmt) -> Result<()> {
        match stmt {
            Stmt::Assignment { target, value } => {
                let val = self.eval_expr(value)?;
                match target {
                    Expr::Variable(name) => {
                        self.assign_variable(name, val)?;
                    }
                    Expr::FunctionCall { name, arguments } if name == "__index__" => {
                        if let Some((root_name, index_exprs)) = Self::collect_index_chain(target) {
                            // Indexed property write: `obj.Prop[i] := v`.
                            if root_name.contains('.')
                                && self.try_indexed_property_write(
                                    root_name,
                                    &index_exprs,
                                    val.clone(),
                                )?
                            {
                                return Ok(());
                            }
                            let indices: Vec<i64> = index_exprs
                                .iter()
                                .map(|e| self.eval_expr(e)?.as_integer())
                                .collect::<Result<_>>()?;
                            // Object/record field element write:
                            // `obj.Field[i] := v` or `Field[i] := v` in a method.
                            if self.try_object_field_index_write(
                                root_name,
                                &indices,
                                val.clone(),
                            )? {
                                return Ok(());
                            }
                            self.runtime.set_nested_element(root_name, &indices, val)?;
                        } else {
                            return Err(anyhow::anyhow!("Unsupported assignment target"));
                        }
                    }
                    Expr::Dereference { expression } => {
                        let ptr = self.eval_expr(expression)?;
                        match ptr {
                            Value::Pointer(id) => {
                                self.heap.insert(id, val);
                            }
                            Value::Nil => {
                                return Err(anyhow::anyhow!("dereference of nil pointer"));
                            }
                            other => return Err(anyhow::anyhow!("cannot dereference {:?}", other)),
                        }
                    }
                    _ => {
                        return Err(anyhow::anyhow!(
                            "Unsupported assignment target: {:?}",
                            target
                        ));
                    }
                }
            }
            Stmt::ProcedureCall { name, arguments } => {
                let name_lower = name.to_lowercase();
                if name_lower == "exit" {
                    let val = if let Some(arg) = arguments.first() {
                        Some(self.eval_expr(arg)?)
                    } else {
                        None
                    };
                    return Err(anyhow::Error::new(EarlyReturn { value: val }));
                } else if name_lower == "inc" {
                    if let Some(first) = arguments.first() {
                        let var_name = match first {
                            Expr::Variable(n) => n.clone(),
                            _ => return Err(anyhow::anyhow!("inc requires a variable")),
                        };
                        let delta = if arguments.len() > 1 {
                            self.eval_expr(&arguments[1])?.as_integer()?
                        } else {
                            1
                        };
                        let current =
                            self.runtime.get_variable_value(&var_name).ok_or_else(|| {
                                anyhow::anyhow!("inc: variable {} not found", var_name)
                            })?;
                        let new_val = match current {
                            Value::Integer(i) => Value::Integer(i + delta),
                            _ => return Err(anyhow::anyhow!("inc requires integer variable")),
                        };
                        self.runtime.set_variable(var_name, new_val);
                    }
                } else if name_lower == "dec" {
                    if let Some(first) = arguments.first() {
                        let var_name = match first {
                            Expr::Variable(n) => n.clone(),
                            _ => return Err(anyhow::anyhow!("dec requires a variable")),
                        };
                        let delta = if arguments.len() > 1 {
                            self.eval_expr(&arguments[1])?.as_integer()?
                        } else {
                            1
                        };
                        let current =
                            self.runtime.get_variable_value(&var_name).ok_or_else(|| {
                                anyhow::anyhow!("dec: variable {} not found", var_name)
                            })?;
                        let new_val = match current {
                            Value::Integer(i) => Value::Integer(i - delta),
                            _ => return Err(anyhow::anyhow!("dec requires integer variable")),
                        };
                        self.runtime.set_variable(var_name, new_val);
                    }
                } else if name_lower == "new" {
                    // New(p): allocate a heap slot and bind its id to p.
                    match arguments.first() {
                        Some(Expr::Variable(var_name)) => {
                            let id = self.heap_alloc(Value::Nil);
                            self.runtime
                                .set_variable(var_name.clone(), Value::Pointer(id));
                        }
                        _ => return Err(anyhow::anyhow!("new requires a pointer variable")),
                    }
                } else if name_lower == "dispose" {
                    // Dispose(p): release the heap slot and set p to nil.
                    if let Some(Expr::Variable(var_name)) = arguments.first() {
                        if let Some(Value::Pointer(id)) = self.runtime.get_variable_value(var_name)
                        {
                            self.heap.remove(&id);
                        }
                        self.runtime.set_variable(var_name.clone(), Value::Nil);
                    } else {
                        return Err(anyhow::anyhow!("dispose requires a pointer variable"));
                    }
                } else if name_lower == "halt" {
                    return Err(anyhow::anyhow!("program halted"));
                } else if name_lower == "setlength" {
                    // setlength(var, n) — resize a string or array
                    if let Some(Expr::Variable(var_name)) = arguments.first() {
                        let new_len = self.eval_expr(&arguments[1])?.as_integer()?;
                        if new_len < 0 {
                            return Err(anyhow::anyhow!("setlength: negative length"));
                        }
                        match self.runtime.get_variable_value(var_name) {
                            Some(Value::String(s)) => {
                                self.runtime.set_variable(
                                    var_name.clone(),
                                    Value::String(s.chars().take(new_len as usize).collect()),
                                );
                            }
                            Some(Value::Array {
                                elements,
                                lower_bound,
                                ..
                            }) => {
                                let new_size = new_len as usize;
                                let mut new_elements = elements.clone();
                                new_elements.resize(new_size, Value::Nil);
                                self.runtime.set_variable(
                                    var_name.clone(),
                                    Value::Array {
                                        elements: new_elements,
                                        lower_bound,
                                    },
                                );
                            }
                            _ => {
                                return Err(anyhow::anyhow!(
                                    "setlength: {} is not a string or array",
                                    var_name
                                ));
                            }
                        }
                    } else {
                        return Err(anyhow::anyhow!("setlength requires a variable"));
                    }
                } else {
                    let args: Vec<Value> = arguments
                        .iter()
                        .map(|arg| self.eval_expr(arg))
                        .collect::<Result<_>>()?;

                    self.call_procedure(name, &args)?;
                }
            }
            Stmt::Block(block) => {
                self.scope_manager.enter_scope();
                for stmt in &block.statements {
                    self.execute_stmt(stmt)?;
                }
                self.scope_manager.exit_scope();
            }
            Stmt::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let cond_val = self.eval_expr(condition)?;
                if self.is_truthy(&cond_val) {
                    for stmt in then_branch {
                        self.execute_stmt(stmt)?;
                    }
                } else if let Some(else_branch) = else_branch {
                    for stmt in else_branch {
                        self.execute_stmt(stmt)?;
                    }
                }
            }
            Stmt::While { condition, body } => loop {
                let cond = self.eval_expr(condition)?;
                if !self.is_truthy(&cond) {
                    break;
                }
                for stmt in body.iter() {
                    self.execute_stmt(stmt)?;
                }
            },
            Stmt::For {
                var_name,
                start,
                end,
                direction,
                body,
            } => {
                let start_val = self.eval_expr(start)?;
                let end_val = self.eval_expr(end)?;

                let (start_num, end_num) = match (start_val, end_val) {
                    (Value::Integer(s), Value::Integer(e)) => (s, e),
                    _ => return Err(anyhow::anyhow!("For loop bounds must be integers")),
                };

                if matches!(direction, ForDirection::To) {
                    for i in start_num..=end_num {
                        self.runtime
                            .set_variable(var_name.clone(), Value::Integer(i));
                        for stmt in body.clone() {
                            self.execute_stmt(&stmt)?;
                        }
                    }
                } else {
                    for i in (end_num..=start_num).rev() {
                        self.runtime
                            .set_variable(var_name.clone(), Value::Integer(i));
                        for stmt in body {
                            self.execute_stmt(stmt)?;
                        }
                    }
                }
            }
            Stmt::Repeat {
                body,
                until_condition,
            } => loop {
                for stmt in body {
                    self.execute_stmt(stmt)?;
                }
                let until_result = self.eval_expr(until_condition)?;
                if self.is_truthy(&until_result) {
                    break;
                }
            },
            Stmt::Case {
                expression,
                branches,
                else_branch,
            } => {
                let expr_val = self.eval_expr(expression)?;
                let mut matched = false;
                for branch in branches {
                    for val_expr in &branch.values {
                        let branch_val = self.eval_expr(val_expr)?;
                        if self.values_equal(&expr_val, &branch_val) {
                            for stmt in &branch.body {
                                self.execute_stmt(stmt)?;
                            }
                            matched = true;
                            break;
                        }
                    }
                    if matched {
                        break;
                    }
                }
                if !matched && let Some(else_stmts) = else_branch {
                    for stmt in else_stmts {
                        self.execute_stmt(stmt)?;
                    }
                }
            }
            Stmt::Try {
                try_block,
                except_clauses,
                finally_block,
            } => {
                let result = (|| {
                    for stmt in try_block {
                        self.execute_stmt(stmt)?;
                    }
                    Ok(()) as Result<()>
                })();
                if let Err(e) = result {
                    let mut handled = false;
                    for clause in except_clauses {
                        if clause.exception_type.is_none()
                            || e.to_string()
                                .to_lowercase()
                                .contains(&clause.exception_type.as_ref().unwrap().to_lowercase())
                        {
                            for stmt in &clause.body {
                                self.execute_stmt(stmt)?;
                            }
                            handled = true;
                            break;
                        }
                    }
                    if !handled {
                        return Err(e);
                    }
                }
                if let Some(finally_stmts) = finally_block {
                    for stmt in finally_stmts {
                        self.execute_stmt(stmt)?;
                    }
                }
            }
            Stmt::Raise {
                exception,
                message: _,
            } => {
                let exc_str = if let Some(exc) = exception {
                    format!("{:?}", self.eval_expr(exc)?)
                } else {
                    "Re-raise".to_string()
                };
                return Err(anyhow::anyhow!("Exception: {}", exc_str));
            }
            Stmt::With {
                variable,
                statements,
            } => {
                let var_val = self.eval_expr(variable)?;
                if let Value::Record { fields, .. } | Value::Object { fields, .. } = var_val {
                    self.scope_manager.enter_scope();
                    for (k, v) in fields {
                        self.runtime.set_variable(k.clone(), v.clone());
                    }
                    for stmt in statements {
                        self.execute_stmt(stmt)?;
                    }
                    self.scope_manager.exit_scope();
                }
            }
            Stmt::Empty => {}
            Stmt::Goto { .. } | Stmt::Label { .. } => {
                return Err(anyhow::anyhow!("Goto/Label not yet supported"));
            }
        }

        Ok(())
    }

    /// Evaluate an expression
    /// Execute multiple statements (for blocks)
    pub fn execute_block_stmts(&mut self, statements: &[Stmt]) -> Result<()> {
        for stmt in statements {
            self.execute_stmt(stmt)?;
        }
        Ok(())
    }
}
