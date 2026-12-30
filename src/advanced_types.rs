//! Advanced type system features
//!
//! Generic types, type inference improvements, operator overloading

use crate::ast::{Expr, GenericParam, Type};
use anyhow::{Result, anyhow};
use std::collections::HashMap;

/// Generic type parameter
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TypeParameter {
    pub name: String,
    pub constraints: Vec<TypeConstraint>,
}

/// Type constraint for generics
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TypeConstraint {
    /// Must implement a specific interface
    Interface(String),
    /// Must be a numeric type
    Numeric,
    /// Must be comparable
    Comparable,
    /// Must be a reference type
    Reference,
}

/// Generic type
#[derive(Debug, Clone)]
pub struct GenericType {
    pub base_type: String,
    pub type_params: Vec<TypeParameter>,
    pub instantiations: Vec<(Vec<String>, Type)>,
}

impl GenericType {
    /// Create a new generic type
    pub fn new(base_type: String, type_params: Vec<TypeParameter>) -> Self {
        Self {
            base_type,
            type_params,
            instantiations: Vec::new(),
        }
    }

    /// Instantiate generic type with concrete types
    pub fn instantiate(&mut self, concrete_types: Vec<Type>) -> Result<Type> {
        // Check number of type parameters
        if concrete_types.len() != self.type_params.len() {
            return Err(anyhow!(
                "Expected {} type parameters, got {}",
                self.type_params.len(),
                concrete_types.len()
            ));
        }

        // Check constraints
        for (param, concrete) in self.type_params.iter().zip(concrete_types.iter()) {
            self.check_constraints(param, concrete)?;
        }

        // Create type key
        let type_key: Vec<String> = concrete_types.iter().map(|t| format!("{:?}", t)).collect();

        // Check if already instantiated
        if let Some((_, instantiated)) =
            self.instantiations.iter().find(|(key, _)| key == &type_key)
        {
            return Ok(instantiated.clone());
        }

        // Create new instantiation
        let instantiated = Type::GenericInstance {
            base_type: self.base_type.clone(),
            type_arguments: concrete_types,
        };

        self.instantiations.push((type_key, instantiated.clone()));
        Ok(instantiated)
    }

    /// Check type constraints
    fn check_constraints(&self, param: &TypeParameter, concrete: &Type) -> Result<()> {
        for constraint in &param.constraints {
            match constraint {
                TypeConstraint::Numeric => {
                    if !matches!(concrete, Type::Integer | Type::Real) {
                        return Err(anyhow!("Type must be numeric"));
                    }
                }
                TypeConstraint::Comparable => {
                    // Most types are comparable
                }
                TypeConstraint::Reference => {
                    if !matches!(concrete, Type::Pointer(_) | Type::String) {
                        return Err(anyhow!("Type must be a reference type"));
                    }
                }
                TypeConstraint::Interface(_) => {
                    // Would check interface implementation
                }
            }
        }
        Ok(())
    }
}

/// Type inference engine
pub struct TypeInference {
    type_vars: HashMap<String, Type>,
    next_type_var: u32,
}

impl TypeInference {
    /// Create a new type inference engine
    pub fn new() -> Self {
        Self {
            type_vars: HashMap::new(),
            next_type_var: 0,
        }
    }

    /// Create a fresh type variable
    pub fn fresh_type_var(&mut self) -> Type {
        let var_name = format!("T{}", self.next_type_var);
        self.next_type_var += 1;
        Type::Generic {
            name: var_name,
            constraints: vec![],
        }
    }

    /// Infer type from expression
    pub fn infer_expr(&mut self, expr: &Expr) -> Result<Type> {
        match expr {
            Expr::Literal(lit) => Ok(match lit {
                crate::ast::Literal::Integer(_) => Type::Integer,
                crate::ast::Literal::Real(_) => Type::Real,
                crate::ast::Literal::Boolean(_) => Type::Boolean,
                crate::ast::Literal::Char(_) => Type::Char,
                crate::ast::Literal::String(_) => Type::String,
                _ => Type::Integer,
            }),

            Expr::Variable(name) => {
                if let Some(typ) = self.type_vars.get(name) {
                    Ok(typ.clone())
                } else {
                    let typ = self.fresh_type_var();
                    self.type_vars.insert(name.clone(), typ.clone());
                    Ok(typ)
                }
            }

            Expr::BinaryOp {
                operator,
                left,
                right,
            } => {
                let left_type = self.infer_expr(left)?;
                let right_type = self.infer_expr(right)?;

                self.unify(&left_type, &right_type)?;

                match operator.as_str() {
                    "+" | "-" | "*" | "/" | "div" | "mod" => Ok(left_type),
                    "=" | "<>" | "<" | "<=" | ">" | ">=" => Ok(Type::Boolean),
                    _ => Ok(left_type),
                }
            }

            _ => Ok(Type::Integer),
        }
    }

    /// Unify two types
    fn unify(&mut self, t1: &Type, t2: &Type) -> Result<()> {
        match (t1, t2) {
            (Type::Integer, Type::Integer) => Ok(()),
            (Type::Real, Type::Real) => Ok(()),
            (Type::Boolean, Type::Boolean) => Ok(()),
            (Type::Integer, Type::Real) | (Type::Real, Type::Integer) => {
                // Allow integer to real promotion
                Ok(())
            }
            _ => Err(anyhow!("Cannot unify types {:?} and {:?}", t1, t2)),
        }
    }

    /// Resolve all type variables
    pub fn resolve(&self) -> HashMap<String, Type> {
        self.type_vars.clone()
    }

    /// Infer variable type from initializer expression
    pub fn infer_from_expr(expr: &Expr) -> Type {
        match expr {
            Expr::Literal(crate::ast::Literal::Integer(_)) => Type::Integer,
            Expr::Literal(crate::ast::Literal::Real(_)) => Type::Real,
            Expr::Literal(crate::ast::Literal::Boolean(_)) => Type::Boolean,
            Expr::Literal(crate::ast::Literal::Char(_)) => Type::Char,
            Expr::Literal(crate::ast::Literal::String(_)) => Type::String,
            Expr::BinaryOp {
                operator,
                left,
                right,
            } => {
                let lt = Self::infer_from_expr(left);
                let rt = Self::infer_from_expr(right);
                match operator.as_str() {
                    "=" | "<>" | "<" | "<=" | ">" | ">=" | "and" | "or" | "xor" => Type::Boolean,
                    _ => {
                        if matches!(lt, Type::Real) || matches!(rt, Type::Real) {
                            Type::Real
                        } else {
                            lt
                        }
                    }
                }
            }
            Expr::UnaryOp { operator, operand } => {
                let t = Self::infer_from_expr(operand);
                if operator == "not" { Type::Boolean } else { t }
            }
            _ => Type::Integer,
        }
    }
}

/// Infer types for block variables that have initial values
pub fn infer_block_variable_types(block: &mut crate::ast::Block) {
    for var_decl in &mut block.vars {
        if let Some(ref expr) = var_decl.initial_value {
            var_decl.variable_type = TypeInference::infer_from_expr(expr);
        }
    }
}

impl Default for TypeInference {
    fn default() -> Self {
        Self::new()
    }
}

/// Stored definition of a user-declared generic type.
pub struct GenericTypeDefinition {
    pub name: String,
    pub type_parameters: Vec<GenericParam>,
    pub body: Type,
}

impl GenericTypeDefinition {
    /// Create a new generic type definition.
    pub fn new(name: String, type_parameters: Vec<GenericParam>, body: Type) -> Self {
        Self {
            name,
            type_parameters,
            body,
        }
    }

    /// Instantiate the generic body by replacing type parameters with concrete types.
    pub fn instantiate(&self, type_arguments: &[Type]) -> Result<Type> {
        if type_arguments.len() != self.type_parameters.len() {
            return Err(anyhow!(
                "Generic type {} expected {} type arguments, got {}",
                self.name,
                self.type_parameters.len(),
                type_arguments.len()
            ));
        }

        let mapping: HashMap<String, Type> = self
            .type_parameters
            .iter()
            .map(|p| p.name.clone())
            .zip(type_arguments.iter().cloned())
            .collect();

        Ok(substitute_type_params(&self.body, &mapping))
    }
}

/// Recursively replace Type::Generic placeholders with concrete types.
pub fn substitute_type_params(typ: &Type, mapping: &HashMap<String, Type>) -> Type {
    match typ {
        Type::Generic { name, .. } => mapping.get(name).cloned().unwrap_or_else(|| typ.clone()),
        Type::Alias { name, target_type } => Type::Alias {
            name: name.clone(),
            target_type: Box::new(substitute_type_params(target_type, mapping)),
        },
        Type::Array {
            index_type,
            element_type,
            range,
        } => Type::Array {
            index_type: Box::new(substitute_type_params(index_type, mapping)),
            element_type: Box::new(substitute_type_params(element_type, mapping)),
            range: *range,
        },
        Type::Record {
            fields,
            is_packed,
            methods,
        } => Type::Record {
            fields: fields
                .iter()
                .map(|(k, v)| (k.clone(), Box::new(substitute_type_params(v, mapping))))
                .collect(),
            is_packed: *is_packed,
            methods: methods.clone(),
        },
        Type::Set { base_type } => Type::Set {
            base_type: Box::new(substitute_type_params(base_type, mapping)),
        },
        Type::File { element_type } => Type::File {
            element_type: element_type
                .as_ref()
                .map(|t| Box::new(substitute_type_params(t, mapping))),
        },
        Type::Pointer(inner) => Type::Pointer(Box::new(substitute_type_params(inner, mapping))),
        Type::GenericInstance {
            base_type,
            type_arguments,
        } => Type::GenericInstance {
            base_type: base_type.clone(),
            type_arguments: type_arguments
                .iter()
                .map(|t| substitute_type_params(t, mapping))
                .collect(),
        },
        _ => typ.clone(),
    }
}

/// Operator overload definition
#[derive(Debug, Clone)]
pub struct OperatorOverload {
    pub operator: OverloadableOperator,
    pub left_type: Type,
    pub right_type: Option<Type>,
    pub return_type: Type,
    pub implementation: String,
}

/// Overloadable operators
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum OverloadableOperator {
    Add,
    Subtract,
    Multiply,
    Divide,
    Equal,
    NotEqual,
    Less,
    Greater,
    Index,
    Call,
}

impl OverloadableOperator {
    /// Convert from operator string
    pub fn from_operator_str(op: &str) -> Option<Self> {
        match op {
            "+" => Some(Self::Add),
            "-" => Some(Self::Subtract),
            "*" => Some(Self::Multiply),
            "/" | "div" => Some(Self::Divide),
            "=" => Some(Self::Equal),
            "<>" => Some(Self::NotEqual),
            "<" => Some(Self::Less),
            ">" => Some(Self::Greater),
            _ => None,
        }
    }

    /// Convert from a Delphi `class operator <Word>` name
    /// (`Add`, `Subtract`, `Multiply`, `Divide`, `Equal`, `NotEqual`,
    /// `Less`, `Greater`). Case-insensitive. Conversions (`Implicit`,
    /// `Explicit`), unary (`Negative`, `Positive`, `Inc`, `Dec`) and shift
    /// operators are not supported.
    pub fn from_operator_word(word: &str) -> Option<Self> {
        match word.to_lowercase().as_str() {
            "add" => Some(Self::Add),
            "subtract" => Some(Self::Subtract),
            "multiply" => Some(Self::Multiply),
            "divide" => Some(Self::Divide),
            "equal" => Some(Self::Equal),
            "notequal" => Some(Self::NotEqual),
            "less" => Some(Self::Less),
            "greater" => Some(Self::Greater),
            _ => None,
        }
    }
}

/// Operator overload registry
pub struct OperatorRegistry {
    overloads: Vec<OperatorOverload>,
}

impl OperatorRegistry {
    /// Create a new operator registry
    pub fn new() -> Self {
        Self {
            overloads: Vec::new(),
        }
    }

    /// True when no overloads are registered — lets hot call sites skip
    /// operand-type computation entirely on programs without `class operator`.
    pub fn is_empty(&self) -> bool {
        self.overloads.is_empty()
    }

    /// Register an operator overload
    pub fn register(&mut self, overload: OperatorOverload) {
        self.overloads.push(overload);
    }

    /// Look up operator overload
    pub fn lookup(
        &self,
        op: &OverloadableOperator,
        left: &Type,
        right: Option<&Type>,
    ) -> Option<&OperatorOverload> {
        self.overloads.iter().find(|o| {
            o.operator == *op
                && format!("{:?}", o.left_type) == format!("{:?}", left)
                && o.right_type.as_ref().map(|t| format!("{:?}", t))
                    == right.map(|t| format!("{:?}", t))
        })
    }

    /// Check if operator is overloaded for types
    pub fn is_overloaded(
        &self,
        op: &OverloadableOperator,
        left: &Type,
        right: Option<&Type>,
    ) -> bool {
        self.lookup(op, left, right).is_some()
    }
}

impl Default for OperatorRegistry {
    fn default() -> Self {
        Self::new()
    }
}

/// Type class for ad-hoc polymorphism
#[derive(Debug, Clone)]
pub struct TypeClass {
    pub name: String,
    pub methods: Vec<TypeClassMethod>,
    pub instances: Vec<TypeClassInstance>,
}

#[derive(Debug, Clone)]
pub struct TypeClassMethod {
    pub name: String,
    pub signature: Type,
}

#[derive(Debug, Clone)]
pub struct TypeClassInstance {
    pub typ: Type,
    pub implementations: HashMap<String, String>,
}

impl TypeClass {
    /// Create a new type class
    pub fn new(name: String) -> Self {
        Self {
            name,
            methods: Vec::new(),
            instances: Vec::new(),
        }
    }

    /// Add a method to the type class
    pub fn add_method(&mut self, name: String, signature: Type) {
        self.methods.push(TypeClassMethod { name, signature });
    }

    /// Add an instance for a type
    pub fn add_instance(&mut self, typ: Type, implementations: HashMap<String, String>) {
        self.instances.push(TypeClassInstance {
            typ,
            implementations,
        });
    }

    /// Check if type implements this type class
    pub fn has_instance(&self, typ: &Type) -> bool {
        self.instances
            .iter()
            .any(|inst| format!("{:?}", inst.typ) == format!("{:?}", typ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_generic_type() {
        let mut generic = GenericType::new(
            "Array".to_string(),
            vec![TypeParameter {
                name: "T".to_string(),
                constraints: vec![],
            }],
        );

        let int_array = generic.instantiate(vec![Type::Integer]).unwrap();
        assert!(matches!(int_array, Type::GenericInstance { .. }));
    }

    #[test]
    fn test_type_inference() {
        let mut inference = TypeInference::new();

        let expr = Expr::Literal(crate::ast::Literal::Integer(42));
        let typ = inference.infer_expr(&expr).unwrap();

        assert_eq!(typ, Type::Integer);
    }

    #[test]
    fn test_operator_overload() {
        let mut registry = OperatorRegistry::new();

        registry.register(OperatorOverload {
            operator: OverloadableOperator::Add,
            left_type: Type::String,
            right_type: Some(Type::String),
            return_type: Type::String,
            implementation: "string_concat".to_string(),
        });

        assert!(registry.is_overloaded(
            &OverloadableOperator::Add,
            &Type::String,
            Some(&Type::String)
        ));
    }
}
