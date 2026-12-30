//! Value arithmetic, comparison, and truthiness helpers (Interpreter impl).

use super::*;

impl Interpreter {
    /// Helper methods for value operations
    pub(super) fn add_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => Ok(Value::Integer(l + r)),
            (Value::Real(l), Value::Real(r)) => Ok(Value::Real(l + r)),
            (Value::Integer(l), Value::Real(r)) => Ok(Value::Real(*l as f64 + *r)),
            (Value::Real(l), Value::Integer(r)) => Ok(Value::Real(*l + *r as f64)),
            (Value::String(l), Value::String(r)) => Ok(Value::String(format!("{}{}", l, r))),
            (Value::Set { elements: l }, Value::Set { elements: r }) => {
                let mut result = l.clone();
                result.extend(r);
                Ok(Value::Set { elements: result })
            }
            _ => Err(anyhow::anyhow!("Incompatible types for addition")),
        }
    }
    pub(super) fn sub_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => Ok(Value::Integer(l - r)),
            (Value::Real(l), Value::Real(r)) => Ok(Value::Real(l - r)),
            (Value::Integer(l), Value::Real(r)) => Ok(Value::Real(*l as f64 - *r)),
            (Value::Real(l), Value::Integer(r)) => Ok(Value::Real(*l - *r as f64)),
            (Value::Set { elements: l }, Value::Set { elements: r }) => {
                let mut result = l.clone();
                result.retain(|e| !r.contains(e));
                Ok(Value::Set { elements: result })
            }
            _ => Err(anyhow::anyhow!("Incompatible types for subtraction")),
        }
    }
    pub(super) fn mul_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => Ok(Value::Integer(l * r)),
            (Value::Real(l), Value::Real(r)) => Ok(Value::Real(l * r)),
            (Value::Integer(l), Value::Real(r)) => Ok(Value::Real(*l as f64 * *r)),
            (Value::Real(l), Value::Integer(r)) => Ok(Value::Real(*l * *r as f64)),
            (Value::Set { elements: l }, Value::Set { elements: r }) => {
                let result: std::collections::HashSet<i64> =
                    l.iter().filter(|e| r.contains(e)).copied().collect();
                Ok(Value::Set { elements: result })
            }
            _ => Err(anyhow::anyhow!("Incompatible types for multiplication")),
        }
    }
    pub(super) fn div_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => {
                if *r == 0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Integer(l / r))
            }
            (Value::Real(l), Value::Real(r)) => {
                if *r == 0.0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Real(l / r))
            }
            (Value::Integer(l), Value::Real(r)) => {
                if *r == 0.0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Real(*l as f64 / *r))
            }
            (Value::Real(l), Value::Integer(r)) => {
                if *r == 0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Real(*l / *r as f64))
            }
            _ => Err(anyhow::anyhow!("Incompatible types for division")),
        }
    }
    pub(super) fn int_div_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => {
                if *r == 0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Integer(l / r))
            }
            _ => Err(anyhow::anyhow!("div requires integer operands")),
        }
    }
    pub(super) fn mod_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => {
                if *r == 0 {
                    return Err(anyhow::anyhow!("Division by zero"));
                }
                Ok(Value::Integer(l % r))
            }
            _ => Err(anyhow::anyhow!("mod requires integer operands")),
        }
    }
    pub(super) fn shl_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => Ok(Value::Integer(l << r)),
            _ => Err(anyhow::anyhow!("shl requires integer operands")),
        }
    }
    pub(super) fn shr_values(&self, left: &Value, right: &Value) -> Result<Value> {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => Ok(Value::Integer(l >> r)),
            _ => Err(anyhow::anyhow!("shr requires integer operands")),
        }
    }
    pub(super) fn compare_values(
        &self,
        left: &Value,
        right: &Value,
        operator: &str,
    ) -> Result<Value> {
        let result = match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => match operator {
                "<" => l < r,
                "<=" => l <= r,
                ">" => l > r,
                ">=" => l >= r,
                _ => false,
            },
            (Value::Real(l), Value::Real(r)) => match operator {
                "<" => l < r,
                "<=" => l <= r,
                ">" => l > r,
                ">=" => l >= r,
                _ => false,
            },
            (Value::String(l), Value::String(r)) => match operator {
                "<" => l < r,
                "<=" => l <= r,
                ">" => l > r,
                ">=" => l >= r,
                _ => false,
            },
            (Value::Char(l), Value::Char(r)) => match operator {
                "<" => l < r,
                "<=" => l <= r,
                ">" => l > r,
                ">=" => l >= r,
                _ => false,
            },
            (Value::Boolean(l), Value::Boolean(r)) => match operator {
                "<" => !*l && *r,
                "<=" => !*l || *r,
                ">" => *l && !*r,
                ">=" => *l || !*r,
                _ => false,
            },
            (Value::Enum { ordinal: l, .. }, Value::Enum { ordinal: r, .. }) => match operator {
                "<" => l < r,
                "<=" => l <= r,
                ">" => l > r,
                ">=" => l >= r,
                _ => false,
            },
            _ => return Err(anyhow::anyhow!("Incompatible types for comparison")),
        };
        Ok(Value::Boolean(result))
    }
    pub(super) fn values_equal(&self, left: &Value, right: &Value) -> bool {
        match (left, right) {
            (Value::Integer(l), Value::Integer(r)) => l == r,
            (Value::Real(l), Value::Real(r)) => (l - r).abs() < f64::EPSILON,
            (Value::String(l), Value::String(r)) => l == r,
            (Value::Boolean(l), Value::Boolean(r)) => l == r,
            (Value::Char(l), Value::Char(r)) => l == r,
            (Value::Nil, Value::Nil) => true,
            (Value::Enum { ordinal: l, .. }, Value::Enum { ordinal: r, .. }) => l == r,
            (Value::Set { elements: l }, Value::Set { elements: r }) => l == r,
            _ => false,
        }
    }
    pub(super) fn is_truthy(&self, value: &Value) -> bool {
        match value {
            Value::Boolean(b) => *b,
            Value::Integer(i) => *i != 0,
            Value::Real(f) => *f != 0.0,
            Value::String(s) => !s.is_empty(),
            Value::Array { elements: arr, .. } => !arr.is_empty(),
            Value::Nil => false,
            Value::Char(_) => true,
            Value::Object { .. } => true,
            Value::Record { .. } => true,
            Value::Enum { .. } => true,
            Value::Set { elements } => !elements.is_empty(),
            Value::Pointer(_) => true,
            Value::Closure { .. } => true,
        }
    }
}
