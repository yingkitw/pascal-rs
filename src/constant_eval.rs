//! Compile-time constant evaluation
//!
//! Evaluates constant expressions at compile time (e.g. const x = 1 + 2).

use crate::ast::{Expr, Literal};
use anyhow::{Result, anyhow};

/// Evaluate a constant expression at compile time.
/// Returns None if the expression is not constant (contains variables, function calls, etc.).
pub fn eval_constant(expr: &Expr) -> Result<Option<Literal>> {
    match expr {
        Expr::Literal(lit) => Ok(Some(lit.clone())),

        Expr::BinaryOp {
            operator,
            left,
            right,
        } => {
            let left_val = match eval_constant(left)? {
                Some(l) => l,
                None => return Ok(None),
            };
            let right_val = match eval_constant(right)? {
                Some(r) => r,
                None => return Ok(None),
            };
            eval_binary_op(operator, &left_val, &right_val).map(Some)
        }

        Expr::UnaryOp { operator, operand } => {
            let val = match eval_constant(operand)? {
                Some(v) => v,
                None => return Ok(None),
            };
            eval_unary_op(operator, &val).map(Some)
        }

        _ => Ok(None), // Variable, function call, etc. - not constant
    }
}

fn eval_binary_op(op: &str, left: &Literal, right: &Literal) -> Result<Literal> {
    match (left, right) {
        (Literal::Integer(l), Literal::Integer(r)) => {
            let result = match op {
                "+" => l + r,
                "-" => l - r,
                "*" => l * r,
                "/" | "div" if *r != 0 => l / r,
                "mod" if *r != 0 => l % r,
                "and" => (*l != 0 && *r != 0) as i64,
                "or" => (*l != 0 || *r != 0) as i64,
                "=" => (l == r) as i64,
                "<>" => (l != r) as i64,
                "<" => (l < r) as i64,
                "<=" => (l <= r) as i64,
                ">" => (l > r) as i64,
                ">=" => (l >= r) as i64,
                _ => return Err(anyhow!("Unknown operator: {}", op)),
            };
            Ok(Literal::Integer(result))
        }

        (Literal::Real(l), Literal::Real(r)) => match op {
            "+" => Ok(Literal::Real(l + r)),
            "-" => Ok(Literal::Real(l - r)),
            "*" => Ok(Literal::Real(l * r)),
            "/" if *r != 0.0 => Ok(Literal::Real(l / r)),
            "=" => Ok(Literal::Boolean((l - r).abs() < f64::EPSILON)),
            "<>" => Ok(Literal::Boolean((l - r).abs() >= f64::EPSILON)),
            "<" => Ok(Literal::Boolean(l < r)),
            "<=" => Ok(Literal::Boolean(l <= r)),
            ">" => Ok(Literal::Boolean(l > r)),
            ">=" => Ok(Literal::Boolean(l >= r)),
            _ => Err(anyhow!("Unknown operator for real: {}", op)),
        },

        (Literal::Boolean(l), Literal::Boolean(r)) => {
            let result = match op {
                "and" => *l && *r,
                "or" => *l || *r,
                "xor" => *l ^ *r,
                "=" => l == r,
                "<>" => l != r,
                _ => return Err(anyhow!("Unknown operator for boolean: {}", op)),
            };
            Ok(Literal::Boolean(result))
        }

        (Literal::Integer(l), Literal::Real(r)) => {
            let lf = *l as f64;
            let rf = *r;
            match op {
                "+" => Ok(Literal::Real(lf + rf)),
                "-" => Ok(Literal::Real(lf - rf)),
                "*" => Ok(Literal::Real(lf * rf)),
                "/" if rf != 0.0 => Ok(Literal::Real(lf / rf)),
                "=" => Ok(Literal::Boolean((lf - rf).abs() < f64::EPSILON)),
                "<>" => Ok(Literal::Boolean((lf - rf).abs() >= f64::EPSILON)),
                "<" => Ok(Literal::Boolean(lf < rf)),
                "<=" => Ok(Literal::Boolean(lf <= rf)),
                ">" => Ok(Literal::Boolean(lf > rf)),
                ">=" => Ok(Literal::Boolean(lf >= rf)),
                _ => Err(anyhow!("Mixed type operator: {}", op)),
            }
        }

        (Literal::Real(l), Literal::Integer(r)) => {
            let lf = *l;
            let rf = *r as f64;
            match op {
                "+" => Ok(Literal::Real(lf + rf)),
                "-" => Ok(Literal::Real(lf - rf)),
                "*" => Ok(Literal::Real(lf * rf)),
                "/" if rf != 0.0 => Ok(Literal::Real(lf / rf)),
                "=" => Ok(Literal::Boolean((lf - rf).abs() < f64::EPSILON)),
                "<>" => Ok(Literal::Boolean((lf - rf).abs() >= f64::EPSILON)),
                "<" => Ok(Literal::Boolean(lf < rf)),
                "<=" => Ok(Literal::Boolean(lf <= rf)),
                ">" => Ok(Literal::Boolean(lf > rf)),
                ">=" => Ok(Literal::Boolean(lf >= rf)),
                _ => Err(anyhow!("Mixed type operator: {}", op)),
            }
        }

        _ => Err(anyhow!(
            "Cannot evaluate {} for {:?} and {:?}",
            op,
            left,
            right
        )),
    }
}

fn eval_unary_op(op: &str, operand: &Literal) -> Result<Literal> {
    match op {
        "-" => match operand {
            Literal::Integer(n) => Ok(Literal::Integer(-n)),
            Literal::Real(r) => Ok(Literal::Real(-r)),
            _ => Err(anyhow!("Negation requires numeric type")),
        },
        "not" => match operand {
            Literal::Boolean(b) => Ok(Literal::Boolean(!b)),
            Literal::Integer(n) => Ok(Literal::Integer(if *n == 0 { 1 } else { 0 })),
            _ => Err(anyhow!("Not requires boolean or integer")),
        },
        "+" => Ok(operand.clone()), // Unary plus is no-op
        _ => Err(anyhow!("Unknown unary operator: {}", op)),
    }
}

/// Check if an expression is a compile-time constant
pub fn is_constant(expr: &Expr) -> bool {
    eval_constant(expr).map(|o| o.is_some()).unwrap_or(false)
}

#[cfg(test)]
mod tests {
    use super::*;

    // ----- helpers: build one-node constant expressions -----

    fn bin(op: &str, l: Literal, r: Literal) -> Result<Option<Literal>> {
        eval_constant(&Expr::BinaryOp {
            operator: op.to_string(),
            left: Box::new(Expr::Literal(l)),
            right: Box::new(Expr::Literal(r)),
        })
    }

    fn un(op: &str, v: Literal) -> Result<Option<Literal>> {
        eval_constant(&Expr::UnaryOp {
            operator: op.to_string(),
            operand: Box::new(Expr::Literal(v)),
        })
    }

    fn int(op: &str, l: i64, r: i64) -> Result<Option<Literal>> {
        bin(op, Literal::Integer(l), Literal::Integer(r))
    }

    fn real(op: &str, l: f64, r: f64) -> Result<Option<Literal>> {
        bin(op, Literal::Real(l), Literal::Real(r))
    }

    fn boolean(op: &str, l: bool, r: bool) -> Result<Option<Literal>> {
        bin(op, Literal::Boolean(l), Literal::Boolean(r))
    }

    fn assert_int(got: Result<Option<Literal>>, want: i64) {
        assert_eq!(got.unwrap(), Some(Literal::Integer(want)));
    }

    fn assert_bool(got: Result<Option<Literal>>, want: bool) {
        assert_eq!(got.unwrap(), Some(Literal::Boolean(want)));
    }

    fn assert_real(got: Result<Option<Literal>>, want: f64) {
        match got.unwrap() {
            Some(Literal::Real(v)) => assert!((v - want).abs() < f64::EPSILON),
            other => panic!("expected Real({want}), got {other:?}"),
        }
    }

    // ----- literals and pass-through -----

    #[test]
    fn test_eval_literal() {
        let expr = Expr::Literal(Literal::Integer(42));
        assert_eq!(eval_constant(&expr).unwrap(), Some(Literal::Integer(42)));
    }

    #[test]
    fn test_is_constant() {
        assert!(is_constant(&Expr::Literal(Literal::Boolean(true))));
        assert!(!is_constant(&Expr::Variable("x".to_string())));
    }

    // ----- integer binary operators -----

    #[test]
    fn test_integer_arithmetic_ops() {
        assert_int(int("+", 2, 3), 5);
        assert_int(int("-", 5, 2), 3);
        assert_int(int("*", 4, 6), 24);
        // Pascal / on integers truncates toward zero
        assert_int(int("/", 7, 2), 3);
        assert_int(int("div", 7, 2), 3);
        assert_int(int("mod", 7, 3), 1);
    }

    #[test]
    fn test_integer_logical_and_comparison_ops() {
        // and/or treat integers as truthy when nonzero
        assert_int(int("and", 5, 3), 1);
        assert_int(int("and", 0, 3), 0);
        assert_int(int("or", 0, 3), 1);
        assert_int(int("or", 0, 0), 0);
        assert_int(int("=", 3, 3), 1);
        assert_int(int("<>", 3, 3), 0);
        assert_int(int("<", 2, 3), 1);
        assert_int(int("<=", 3, 3), 1);
        assert_int(int(">", 2, 3), 0);
        assert_int(int(">=", 2, 3), 0);
    }

    #[test]
    fn test_integer_division_by_zero_is_error() {
        assert!(int("/", 1, 0).is_err());
        assert!(int("div", 1, 0).is_err());
        assert!(int("mod", 1, 0).is_err());
    }

    #[test]
    fn test_integer_unknown_operator_is_error() {
        assert!(int("xor", 1, 1).is_err());
        assert!(int("shl", 1, 1).is_err());
    }

    // ----- real binary operators -----

    #[test]
    fn test_real_arithmetic_ops() {
        assert_real(real("+", 1.5, 2.5), 4.0);
        assert_real(real("-", 5.5, 2.0), 3.5);
        assert_real(real("*", 1.5, 4.0), 6.0);
        assert_real(real("/", 7.5, 2.0), 3.75);
    }

    #[test]
    fn test_real_comparison_ops() {
        assert_bool(real("=", 1.5, 1.5), true);
        assert_bool(real("=", 1.5, 2.5), false);
        assert_bool(real("<>", 1.5, 2.5), true);
        assert_bool(real("<>", 1.5, 1.5), false);
        assert_bool(real("<", 1.5, 2.5), true);
        assert_bool(real("<=", 2.5, 2.5), true); // distinguishes <= from <
        assert_bool(real(">", 1.5, 2.5), false);
        assert_bool(real(">=", 2.5, 2.5), true); // distinguishes >= from >
    }

    #[test]
    fn test_real_division_by_zero_is_error() {
        assert!(real("/", 1.5, 0.0).is_err());
    }

    #[test]
    fn test_real_integer_operator_is_error() {
        // Real/Real has no boolean arithmetic or div operators
        assert!(real("and", 1.0, 1.0).is_err());
        assert!(real("div", 7.0, 2.0).is_err());
    }

    // ----- mixed integer/real operators (both orders) -----

    #[test]
    fn test_mixed_int_real_ops() {
        assert_real(bin("+", Literal::Integer(2), Literal::Real(0.5)), 2.5);
        assert_real(bin("-", Literal::Integer(5), Literal::Real(2.5)), 2.5);
        assert_real(bin("*", Literal::Integer(3), Literal::Real(1.5)), 4.5);
        assert_real(bin("/", Literal::Integer(7), Literal::Real(2.0)), 3.5);
        assert_bool(bin("=", Literal::Integer(2), Literal::Real(2.0)), true);
        assert_bool(bin("<>", Literal::Integer(2), Literal::Real(2.5)), true);
        assert_bool(bin("<", Literal::Integer(2), Literal::Real(2.5)), true);
    }

    #[test]
    fn test_mixed_real_int_ops() {
        assert_real(bin("+", Literal::Real(1.5), Literal::Integer(1)), 2.5);
        assert_real(bin("-", Literal::Real(1.5), Literal::Integer(1)), 0.5);
        assert_real(bin("*", Literal::Real(1.5), Literal::Integer(1)), 1.5);
        assert_real(bin("/", Literal::Real(7.5), Literal::Integer(2)), 3.75);
        assert_bool(bin(">", Literal::Real(1.5), Literal::Integer(1)), true);
        assert_bool(bin("<=", Literal::Real(1.5), Literal::Integer(1)), false);
    }

    #[test]
    fn test_mixed_division_by_zero_is_error_both_orders() {
        assert!(bin("/", Literal::Integer(1), Literal::Real(0.0)).is_err());
        assert!(bin("/", Literal::Real(1.5), Literal::Integer(0)).is_err());
    }

    #[test]
    fn test_mixed_unknown_operator_is_error() {
        // Integer/Real arm has no boolean arithmetic or div/mod operators
        assert!(bin("and", Literal::Integer(1), Literal::Real(1.0)).is_err());
        assert!(bin("mod", Literal::Integer(7), Literal::Real(2.0)).is_err());
        assert!(bin("div", Literal::Real(7.0), Literal::Integer(2)).is_err());
    }

    // ----- boolean binary operators -----

    #[test]
    fn test_boolean_binary_ops() {
        assert_bool(boolean("and", true, true), true);
        assert_bool(boolean("and", true, false), false);
        assert_bool(boolean("or", false, true), true);
        assert_bool(boolean("or", false, false), false);
        assert_bool(boolean("xor", true, false), true);
        assert_bool(boolean("xor", true, true), false);
        assert_bool(boolean("=", true, true), true);
        assert_bool(boolean("=", true, false), false);
        assert_bool(boolean("<>", true, false), true);
        assert_bool(boolean("<>", false, false), false);
    }

    #[test]
    fn test_boolean_unknown_operator_is_error() {
        assert!(boolean("+", true, true).is_err());
        assert!(boolean("<", true, false).is_err());
    }

    // ----- incompatible operand types -----

    #[test]
    fn test_string_operands_are_error() {
        let s = Literal::String("a".to_string());
        assert!(bin("+", s.clone(), Literal::Integer(1)).is_err());
        assert!(bin("=", s, Literal::String("b".to_string())).is_err());
    }

    // ----- unary operators -----

    #[test]
    fn test_unary_ops() {
        assert_int(un("-", Literal::Integer(5)), -5);
        assert_real(un("-", Literal::Real(1.5)), -1.5);
        assert_bool(un("not", Literal::Boolean(true)), false);
        // not on integers: 0 -> 1, nonzero -> 0
        assert_int(un("not", Literal::Integer(0)), 1);
        assert_int(un("not", Literal::Integer(7)), 0);
        // unary plus is the identity
        assert_int(un("+", Literal::Integer(5)), 5);
        assert_real(un("+", Literal::Real(1.5)), 1.5);
    }

    #[test]
    fn test_unary_type_errors() {
        assert!(un("-", Literal::Boolean(true)).is_err());
        assert!(un("not", Literal::String("x".to_string())).is_err());
        assert!(un("$", Literal::Integer(1)).is_err());
    }

    // ----- nesting and non-constant propagation -----

    #[test]
    fn test_eval_binary_op() {
        let expr = Expr::BinaryOp {
            operator: "+".to_string(),
            left: Box::new(Expr::Literal(Literal::Integer(1))),
            right: Box::new(Expr::Literal(Literal::Integer(2))),
        };
        assert_eq!(eval_constant(&expr).unwrap(), Some(Literal::Integer(3)));
    }

    #[test]
    fn test_nested_constant_expression() {
        // (1 + 2) * 4 -> 12
        let expr = Expr::BinaryOp {
            operator: "*".to_string(),
            left: Box::new(Expr::BinaryOp {
                operator: "+".to_string(),
                left: Box::new(Expr::Literal(Literal::Integer(1))),
                right: Box::new(Expr::Literal(Literal::Integer(2))),
            }),
            right: Box::new(Expr::Literal(Literal::Integer(4))),
        };
        assert_eq!(eval_constant(&expr).unwrap(), Some(Literal::Integer(12)));
    }

    #[test]
    fn test_unary_inside_binary() {
        // (-5) + 2 -> -3
        assert_int(bin("+", Literal::Integer(-5), Literal::Integer(2)), -3);
        let expr = Expr::BinaryOp {
            operator: "+".to_string(),
            left: Box::new(Expr::UnaryOp {
                operator: "-".to_string(),
                operand: Box::new(Expr::Literal(Literal::Integer(5))),
            }),
            right: Box::new(Expr::Literal(Literal::Integer(2))),
        };
        assert_eq!(eval_constant(&expr).unwrap(), Some(Literal::Integer(-3)));
    }

    #[test]
    fn test_non_constant_operand_propagates_none() {
        let var = || Expr::Variable("x".to_string());
        let half = Expr::BinaryOp {
            operator: "+".to_string(),
            left: Box::new(var()),
            right: Box::new(Expr::Literal(Literal::Integer(1))),
        };
        assert_eq!(eval_constant(&half).unwrap(), None);
        let neg = Expr::UnaryOp {
            operator: "-".to_string(),
            operand: Box::new(var()),
        };
        assert_eq!(eval_constant(&neg).unwrap(), None);
    }
}
