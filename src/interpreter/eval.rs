//! Expression evaluation (Interpreter impl).

use super::*;

impl Interpreter {
    /// Evaluate an expression
    pub fn eval_expr(&mut self, expr: &Expr) -> Result<Value> {
        match expr {
            Expr::Literal(literal) => self.eval_literal(literal),
            Expr::Variable(name) => self.eval_variable(name),
            Expr::BinaryOp {
                left,
                operator,
                right,
            } => {
                match operator.as_str() {
                    "and" => {
                        let left_val = self.eval_expr(left)?;
                        if !self.is_truthy(&left_val) {
                            Ok(Value::Boolean(false))
                        } else {
                            let right_val = self.eval_expr(right)?;
                            Ok(Value::Boolean(self.is_truthy(&right_val)))
                        }
                    }
                    "or" => {
                        let left_val = self.eval_expr(left)?;
                        if self.is_truthy(&left_val) {
                            Ok(Value::Boolean(true))
                        } else {
                            let right_val = self.eval_expr(right)?;
                            Ok(Value::Boolean(self.is_truthy(&right_val)))
                        }
                    }
                    "xor" => {
                        let left_val = self.eval_expr(left)?;
                        let right_val = self.eval_expr(right)?;
                        Ok(Value::Boolean(
                            self.is_truthy(&left_val) ^ self.is_truthy(&right_val),
                        ))
                    }
                    _ => {
                        let left_val = self.eval_expr(left)?;
                        let right_val = self.eval_expr(right)?;
                        // Operator overloading for record/object types.
                        if let Some(impl_name) =
                            self.try_operator_overload(operator, &left_val, &right_val)
                        {
                            return self.call_function(&impl_name, &[left_val, right_val]);
                        }
                        match operator.as_str() {
                            "+" => self.add_values(&left_val, &right_val),
                            "-" => self.sub_values(&left_val, &right_val),
                            "*" => self.mul_values(&left_val, &right_val),
                            "/" => self.div_values(&left_val, &right_val),
                            "div" => self.int_div_values(&left_val, &right_val),
                            "mod" => self.mod_values(&left_val, &right_val),
                            "shl" => self.shl_values(&left_val, &right_val),
                            "shr" => self.shr_values(&left_val, &right_val),
                            "=" => Ok(Value::Boolean(self.values_equal(&left_val, &right_val))),
                            "<>" => Ok(Value::Boolean(!self.values_equal(&left_val, &right_val))),
                            "<" | "<=" | ">" | ">=" => {
                                self.compare_values(&left_val, &right_val, operator)
                            }
                            "in" => match (&left_val, &right_val) {
                                (Value::Integer(n), Value::Set { elements }) => {
                                    Ok(Value::Boolean(elements.contains(n)))
                                }
                                (Value::Enum { ordinal, .. }, Value::Set { elements }) => {
                                    Ok(Value::Boolean(elements.contains(ordinal)))
                                }
                                _ => Err(anyhow::anyhow!("in requires ordinal value and set")),
                            },
                            _ => Err(anyhow::anyhow!("Unsupported operator: {}", operator)),
                        }
                    }
                }
            }
            Expr::UnaryOp { operator, operand } => {
                let right_val = self.eval_expr(operand)?;
                match operator.as_str() {
                    "-" => match right_val {
                        Value::Integer(i) => Ok(Value::Integer(-i)),
                        Value::Real(f) => Ok(Value::Real(-f)),
                        _ => Err(anyhow::anyhow!("Unary minus requires numeric operand")),
                    },
                    "+" => Ok(right_val), // Unary plus
                    "not" => Ok(Value::Boolean(!self.is_truthy(&right_val))),
                    _ => Err(anyhow::anyhow!("Unsupported unary operator: {}", operator)),
                }
            }
            Expr::Set { elements } => {
                let mut set = std::collections::HashSet::new();
                for e in elements {
                    let val = self.eval_expr(e)?;
                    set.insert(val.as_integer()?);
                }
                Ok(Value::Set { elements: set })
            }
            Expr::FunctionCall { name, arguments } => {
                // Indexed property read: `obj.Prop[i]` arrives as nested
                // `__index__` calls over `Variable("obj.Prop")`; the
                // receiver/property must stay unevaluated so the getter
                // receives the subscript values.
                if name == "__index__" {
                    let mut index_exprs = Vec::new();
                    if let Some(root) = Self::flatten_index_root(expr, &mut index_exprs)
                        && let Some(result) = self.try_indexed_property_read(root, &index_exprs)?
                    {
                        return Ok(result);
                    }
                }
                // Inline pointer dereference-then-call is handled by __index__/dot logic elsewhere;
                // closures stored in a variable are callable directly.
                let args: Vec<Value> = arguments
                    .iter()
                    .map(|arg| self.eval_expr(arg))
                    .collect::<Result<_>>()?;

                self.call_function(name, &args)
            }
            Expr::AddressOf { expression } => {
                let val = self.eval_expr(expression)?;
                let id = self.heap_alloc(val);
                Ok(Value::Pointer(id))
            }
            Expr::Dereference { expression } => {
                let ptr = self.eval_expr(expression)?;
                match ptr {
                    Value::Pointer(id) => self
                        .heap
                        .get(&id)
                        .cloned()
                        .ok_or_else(|| anyhow::anyhow!("dangling pointer")),
                    Value::Nil => Err(anyhow::anyhow!("dereference of nil pointer")),
                    other => Err(anyhow::anyhow!(
                        "cannot dereference non-pointer value {:?}",
                        other
                    )),
                }
            }
            Expr::TypeCast {
                target_type,
                expression,
            } => self.eval_type_cast(target_type, expression),
            Expr::SizeOf { type_or_expression } => {
                // Best-effort: size in bytes of the evaluated value's kind.
                let val = self.eval_expr(type_or_expression)?;
                Ok(Value::Integer(Self::value_size(&val)))
            }
            Expr::Is {
                expression,
                type_name,
            } => {
                let val = self.eval_expr(expression)?;
                let matches = match &val {
                    Value::Object { class_name, .. } => self.class_is_a(class_name, type_name),
                    _ => false,
                };
                Ok(Value::Boolean(matches))
            }
            Expr::As {
                expression,
                type_name,
            } => {
                let val = self.eval_expr(expression)?;
                if matches!(&val, Value::Object { class_name, .. } if self.class_is_a(class_name, type_name))
                {
                    Ok(val)
                } else {
                    Err(anyhow::anyhow!("Invalid type cast to {}", type_name))
                }
            }
            Expr::Inherited { member } => self.call_inherited(member.as_deref(), &[]),
            Expr::Lambda {
                params,
                body,
                return_type,
                ..
            } => {
                // Capture the currently-visible variable environment.
                let captured = self.runtime.all_scope_variables();
                Ok(Value::Closure {
                    params: params.iter().map(|p| (p.name.clone(), p.is_var)).collect(),
                    body: (**body).clone(),
                    is_function: return_type.is_some(),
                    return_type_name: match return_type {
                        Some(Type::Integer) | Some(Type::Simple(SimpleType::Integer)) => {
                            "integer".to_string()
                        }
                        Some(Type::Real) | Some(Type::Simple(SimpleType::Real)) => {
                            "real".to_string()
                        }
                        Some(Type::Boolean) | Some(Type::Simple(SimpleType::Boolean)) => {
                            "boolean".to_string()
                        }
                        Some(Type::Char) | Some(Type::Simple(SimpleType::Char)) => {
                            "char".to_string()
                        }
                        Some(Type::String) | Some(Type::Simple(SimpleType::String)) => {
                            "string".to_string()
                        }
                        _ => String::new(),
                    },
                    captured,
                })
            }
        }
    }

    /// Compute a rough byte size for a runtime value (for `SizeOf`).
    /// Compute a rough byte size for a runtime value (for `SizeOf`).
    fn value_size(val: &Value) -> i64 {
        match val {
            Value::Integer(_) | Value::Pointer(_) | Value::Enum { .. } => 8,
            Value::Real(_) => 8,
            Value::Boolean(_) => 1,
            Value::Char(_) => 1,
            Value::String(s) => s.len() as i64,
            Value::Array { elements, .. } => elements.iter().map(Self::value_size).sum(),
            Value::Record { fields, .. } => fields.values().map(Self::value_size).sum(),
            Value::Set { elements } => elements.len() as i64,
            Value::Nil => 0,
            Value::Object { fields, .. } => fields.values().map(Self::value_size).sum::<i64>() + 8,
            Value::Closure { .. } => 0,
        }
    }

    /// Walk the class inheritance chain to test `is`/`as` conformance.
    /// `target` may be a class name or an interface name (directly listed in a
    /// class's `implements` clause, or inherited through an interface parent).
    /// Walk the class inheritance chain to test `is`/`as` conformance.
    /// `target` may be a class name or an interface name (directly listed in a
    /// class's `implements` clause, or inherited through an interface parent).
    fn class_is_a(&self, class_name: &str, target: &str) -> bool {
        if class_name.eq_ignore_ascii_case(target) {
            return true;
        }
        let mut current = class_name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.to_lowercase()) {
            let Some(class) = self.find_class(&current) else {
                return false;
            };
            if class
                .interfaces
                .iter()
                .any(|i| self.interface_is_a(i, target))
            {
                return true;
            }
            match &class.parent {
                Some(parent) => {
                    if parent.eq_ignore_ascii_case(target) {
                        return true;
                    }
                    current = parent.clone();
                }
                None => return false,
            }
        }
        false
    }

    /// Validate generic type arguments against declared parameter constraints.
    /// Supported constraints: `class` (argument must be a class type), a class
    /// name (argument must be that class or a descendant), or an interface name
    /// (argument's class must implement it, directly or via interface parents).
    /// Validate generic type arguments against declared parameter constraints.
    /// Supported constraints: `class` (argument must be a class type), a class
    /// name (argument must be that class or a descendant), or an interface name
    /// (argument's class must implement it, directly or via interface parents).
    pub(super) fn check_generic_constraints(
        &self,
        def: &GenericTypeDefinition,
        type_arguments: &[Type],
    ) -> Result<()> {
        for (param, arg) in def.type_parameters.iter().zip(type_arguments.iter()) {
            let Some(constraint) = &param.constraint else {
                continue;
            };
            let arg_name = match arg {
                Type::Alias { name, .. } | Type::Generic { name, .. } => Some(name.as_str()),
                _ => None,
            };
            let satisfied = if constraint.eq_ignore_ascii_case("class") {
                arg_name.is_some_and(|n| self.find_class(n).is_some())
            } else if self.interface_registry.get(constraint).is_some() {
                arg_name.is_some_and(|n| self.class_is_a(n, constraint))
            } else if self.find_class(constraint).is_some() {
                arg_name.is_some_and(|n| self.class_is_a(n, constraint))
            } else {
                return Err(anyhow::anyhow!(
                    "unknown generic constraint '{}' on type parameter '{}' of '{}'",
                    constraint,
                    param.name,
                    def.name
                ));
            };
            if !satisfied {
                return Err(anyhow::anyhow!(
                    "type argument does not satisfy constraint '{}' of generic type '{}'",
                    constraint,
                    def.name
                ));
            }
        }
        Ok(())
    }

    /// Test whether interface `iface_name` is `target` or inherits from it.
    /// Test whether interface `iface_name` is `target` or inherits from it.
    fn interface_is_a(&self, iface_name: &str, target: &str) -> bool {
        if iface_name.eq_ignore_ascii_case(target) {
            return true;
        }
        let mut current = iface_name.to_string();
        let mut seen = std::collections::HashSet::new();
        while seen.insert(current.to_lowercase()) {
            let Some(iface) = self.interface_registry.get(&current) else {
                return false;
            };
            match &iface.parent {
                Some(parent) => {
                    if parent.eq_ignore_ascii_case(target) {
                        return true;
                    }
                    current = parent.clone();
                }
                None => return false,
            }
        }
        false
    }

    /// Evaluate a type cast expression.
    /// Evaluate a type cast expression.
    fn eval_type_cast(&mut self, target_type: &Type, expression: &Expr) -> Result<Value> {
        let val = self.eval_expr(expression)?;
        Ok(match target_type {
            Type::Integer | Type::Simple(SimpleType::Integer) => Value::Integer(val.as_integer()?),
            Type::Real | Type::Simple(SimpleType::Real) => Value::Real(val.as_real()?),
            Type::Boolean | Type::Simple(SimpleType::Boolean) => Value::Boolean(val.as_boolean()?),
            Type::Char | Type::Simple(SimpleType::Char) => match val {
                Value::Integer(i) => Value::Char(char::from_u32(i as u32).unwrap_or('\0')),
                Value::String(s) => Value::Char(s.chars().next().unwrap_or('\0')),
                other => other,
            },
            Type::String | Type::Simple(SimpleType::String) => match val {
                Value::Integer(i) => Value::String(i.to_string()),
                Value::Real(r) => Value::String(r.to_string()),
                Value::Char(c) => Value::String(c.to_string()),
                other => other,
            },
            _ => val,
        })
    }

    /// Evaluate a literal value
    /// Evaluate a literal value
    pub fn eval_literal(&mut self, literal: &Literal) -> Result<Value> {
        match literal {
            Literal::Integer(i) => Ok(Value::Integer(*i)),
            Literal::Real(f) => Ok(Value::Real(*f)),
            Literal::String(s) => Ok(Value::String(self.string_pool.intern(s))),
            Literal::Boolean(b) => Ok(Value::Boolean(*b)),
            Literal::Char(c) => Ok(Value::Char(*c)),
            Literal::Nil => Ok(Value::Nil),
            Literal::WideString(_) => todo!("WideString literals not implemented"),
            Literal::Set(_) => todo!("Set literals not implemented"),
        }
    }
}
