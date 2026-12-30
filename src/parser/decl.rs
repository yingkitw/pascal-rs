//! Declaration parsing for the Pascal parser

use crate::ParseError;
use crate::ast::{Block, FieldVisibility, SimpleType, Type, VariableDecl};
use crate::constant_eval;
use crate::parser::{ParseResult, Parser};
use crate::tokens::Token;
impl<'a> Parser<'a> {
    /// Parse a block (declarations + compound statement)
    /// Declaration sections (const, type, var, function, procedure) can appear in any order.
    pub fn parse_block(&mut self) -> ParseResult<Block> {
        let mut consts = vec![];
        let mut types = vec![];
        let mut vars = vec![];
        let mut procedures = vec![];
        let mut functions = vec![];
        let mut classes = vec![];
        let mut interfaces = vec![];

        loop {
            if self.check(Token::Const) {
                self.advance();
                while let Some(Token::Identifier(name)) = self.peek() {
                    let name = name.clone();
                    self.advance();
                    self.consume_or_skip(Token::Equal, &[Token::Var, Token::Begin]);

                    if let Some(literal) = self.parse_const_value()? {
                        consts.push(crate::ast::ConstDecl {
                            name,
                            value: literal,
                            visibility: FieldVisibility::Public,
                        });
                    }

                    self.consume_or_skip(Token::Semicolon, &[Token::Var, Token::Begin]);
                }
            } else if self.check(Token::Type) {
                self.advance();
                while let Some(Token::Identifier(name)) = self.peek() {
                    let name = name.clone();
                    self.advance();
                    let type_parameters = self.parse_type_parameters()?;
                    self.consume_or_skip(Token::Equal, &[Token::Var, Token::Begin]);

                    self.generic_params = type_parameters.iter().map(|p| p.name.clone()).collect();

                    // Check if this is a class declaration
                    if self.check(Token::Class) {
                        // The 'class' keyword is the current token; consume it
                        // before delegating to parse_class_decl_after_keyword
                        // (the type name was already consumed above as `name`).
                        self.advance();
                        if let Ok(mut class_decl) = self.parse_class_decl_after_keyword() {
                            class_decl.name = name;
                            classes.push(class_decl);
                        }
                    } else if self.check(Token::Interface) {
                        // `IFoo = interface ... end;` — method signatures only.
                        self.advance();
                        if let Ok(mut iface) = self.parse_interface_decl_after_keyword() {
                            iface.name = name;
                            self.interface_names.push(iface.name.clone());
                            interfaces.push(iface);
                        }
                    } else if let Ok(type_def) = self.parse_type() {
                        types.push(crate::ast::TypeDecl {
                            name,
                            type_definition: type_def,
                            visibility: FieldVisibility::Public,
                            type_parameters,
                        });
                    }

                    self.generic_params.clear();
                    self.consume_or_skip(Token::Semicolon, &[Token::Var, Token::Begin]);
                }
            } else if self.check(Token::Var) {
                self.advance();
                while let Some(Token::Identifier(_)) = self.peek() {
                    let mut names = vec![];
                    loop {
                        if let Some(Token::Identifier(name)) = self.current_token.take() {
                            names.push(name);
                            self.advance();
                        }
                        if self.check(Token::Comma) {
                            self.advance();
                        } else {
                            break;
                        }
                    }
                    self.consume_or_skip(Token::Colon, &[Token::Begin]);

                    let var_type = self
                        .parse_type()
                        .unwrap_or(Type::Simple(SimpleType::Integer));

                    for name in names {
                        vars.push(VariableDecl {
                            name,
                            variable_type: var_type.clone(),
                            initial_value: None,
                            visibility: FieldVisibility::Public,
                            is_absolute: false,
                            absolute_address: None,
                        });
                    }

                    self.consume_or_skip(Token::Semicolon, &[Token::Begin]);
                }
            } else if self.check(Token::Procedure) {
                self.advance();
                let proc = self.parse_procedure_decl()?;
                procedures.push(proc);
            } else if self.check(Token::Function) {
                self.advance();
                let func = self.parse_function_decl()?;
                functions.push(func);
            } else if self.check(Token::Class) {
                // `class operator TPoint.Add(A, B: TPoint): TPoint;` — Delphi
                // advanced-record operator overload implementation head. It is
                // a function with a qualified name; the interpreter registers
                // the overload itself from the record's `class operator`
                // signature and dispatches to this function by name.
                self.advance();
                if !self.check(Token::Operator) {
                    return Err(ParseError::UnexpectedToken(
                        "expected 'operator' after 'class' (record operator overload impl head)"
                            .to_string(),
                    ));
                }
                self.advance();
                let func = self.parse_function_decl()?;
                functions.push(func);
            } else {
                break;
            }
        }

        // Parse compound statement
        let statements = self.parse_compound_statement_int()?;

        Ok(Block {
            consts,
            types,
            vars,
            procedures,
            functions,
            classes,
            interfaces,
            statements,
        })
    }

    /// Whether `name` matches an interface declared earlier in this parse.
    /// Parse compound statement for blocks - delegates to the full statement parser
    fn parse_compound_statement_int(&mut self) -> ParseResult<Vec<crate::ast::Statement>> {
        self.parse_compound_statement()
    }

    /// Parse a constant value: expression that must evaluate to a compile-time constant
    /// Parse a constant value: expression that must evaluate to a compile-time constant
    pub(super) fn parse_const_value(&mut self) -> ParseResult<Option<crate::ast::Literal>> {
        let expr = self.parse_expression()?;
        match expr {
            Some(e) => match constant_eval::eval_constant(&e) {
                Ok(Some(lit)) => Ok(Some(lit)),
                Ok(None) => {
                    self.errors.push(ParseError::CompilationError(
                        "constant expression required for const".to_string(),
                    ));
                    Ok(None)
                }
                Err(e) => {
                    self.errors.push(ParseError::CompilationError(format!(
                        "invalid constant expression: {}",
                        e
                    )));
                    Ok(None)
                }
            },
            None => Ok(None),
        }
    }

    /// Parse one array index range: `lower..upper` (returns Some((lo, hi)))
    /// or an anonymous index type (returns None range, defaults to integer).
    /// Used by `parse_type` to handle both single-dim and multi-dim arrays.
    /// Parse one array index range: `lower..upper` (returns Some((lo, hi)))
    /// or an anonymous index type (returns None range, defaults to integer).
    /// Used by `parse_type` to handle both single-dim and multi-dim arrays.
    pub(super) fn parse_array_range(&mut self) -> Result<(Option<(i64, i64)>, Type), ParseError> {
        if let Some(Token::IntegerLiteral(start)) = self.peek() {
            let start_val = *start;
            self.advance();
            if self.check(Token::Range) {
                self.advance();
                if let Some(Token::IntegerLiteral(end)) = self.peek() {
                    let end_val = *end;
                    self.advance();
                    Ok((
                        Some((start_val, end_val)),
                        Type::Simple(SimpleType::Integer),
                    ))
                } else {
                    Ok((None, Type::Simple(SimpleType::Integer)))
                }
            } else {
                Ok((None, Type::Simple(SimpleType::Integer)))
            }
        } else {
            Ok((None, Type::Simple(SimpleType::Integer)))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_program_header() {
        let source = "program Test;";
        let mut parser = Parser::new(source);
        let name = parser.parse_program_header();
        assert!(name.is_ok());
        assert_eq!(name.unwrap(), "Test");
    }

    #[test]
    fn test_parse_uses_clause() {
        let source = "uses SysUtils, Classes;";
        let mut parser = Parser::new(source);
        let uses = parser.parse_uses_clause();
        assert!(uses.is_ok());
        assert_eq!(uses.unwrap().len(), 2);
    }

    #[test]
    fn test_parse_type() {
        let source = "integer";
        let mut parser = Parser::new(source);
        let typ = parser.parse_type();
        assert!(typ.is_ok());
    }

    #[test]
    fn test_parse_unit() {
        let source = r#"
unit TestUnit;

interface

uses
  SysUtils;

function Add(a, b: integer): integer;

implementation

function Add(a, b: integer): integer;
begin
  result := a + b;
end;

end.
"#;

        let mut parser = Parser::new(source);
        let result = parser.parse_unit();
        assert!(result.is_ok(), "Parse error: {:?}", result.err());

        let unit = result.unwrap();
        assert_eq!(unit.name, "TestUnit");
        assert_eq!(unit.interface.functions.len(), 1);
        assert_eq!(unit.interface.functions[0].name, "Add");
    }

    #[test]
    fn test_parse_multi_dim_array_type() {
        // Inline multi-dim array type: array[1..3, 1..4] of integer
        let source = "program T; var m: array[1..3, 1..4] of integer; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let var = &program.block.vars[0];
        // Outer dim is 1..3, inner is 1..4, element type is integer.
        match &var.variable_type {
            Type::Array {
                range: outer,
                element_type,
                ..
            } => {
                assert_eq!(*outer, Some((1, 3)), "outer dim range");
                match element_type.as_ref() {
                    Type::Array {
                        range: inner,
                        element_type: innermost,
                        ..
                    } => {
                        assert_eq!(*inner, Some((1, 4)), "inner dim range");
                        assert_eq!(
                            **innermost,
                            Type::Simple(SimpleType::Integer),
                            "innermost element type"
                        );
                    }
                    other => panic!("expected nested Array, got {:?}", other),
                }
            }
            other => panic!("expected outer Array, got {:?}", other),
        }
    }

    #[test]
    fn test_parse_three_dim_array_type() {
        let source = "program T; var c: array[1..2, 1..2, 1..2] of real; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let var = &program.block.vars[0];
        // Drill through 3 nested Array types and verify innermost is real.
        let mut current = &var.variable_type;
        let mut depth = 0;
        loop {
            match current {
                Type::Array { element_type, .. } => {
                    depth += 1;
                    current = element_type;
                }
                Type::Simple(SimpleType::Real) => {
                    assert_eq!(depth, 3, "expected 3 array dims, got {}", depth);
                    return;
                }
                other => panic!("expected nested Array at depth {}, got {:?}", depth, other),
            }
        }
    }

    #[test]
    fn test_parse_single_dim_array_still_works() {
        // Regression guard: single-dim array parsing must still produce a flat
        // Array{...} with the element type being whatever was after `of`.
        let source = "program T; var a: array[1..10] of integer; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let var = &program.block.vars[0];
        match &var.variable_type {
            Type::Array {
                range,
                element_type,
                ..
            } => {
                assert_eq!(*range, Some((1, 10)));
                assert_eq!(**element_type, Type::Simple(SimpleType::Integer));
            }
            other => panic!("expected single-dim Array, got {:?}", other),
        }
    }

    #[test]
    fn test_parse_class_with_inline_function_body() {
        // type TFoo = class function F: integer; begin F := 42 end; end;
        // Verifies the parser accepts inline method bodies inside a type-section
        // class declaration and stores them in MethodDecl.block.
        let source = "program T; type TFoo = class function GetValue: integer; begin GetValue := 42 end; end; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let classes = &program.block.classes;
        assert_eq!(classes.len(), 1);
        assert_eq!(classes[0].name, "TFoo");
        assert_eq!(classes[0].methods.len(), 1);
        assert_eq!(classes[0].methods[0].name, "GetValue");
        assert!(
            classes[0].methods[0].block.is_some(),
            "inline method body should populate MethodDecl.block"
        );
    }

    #[test]
    fn test_parse_class_with_inline_procedure_body() {
        let source = "program T; type TFoo = class procedure DoIt; begin end; end; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let cls = &program.block.classes[0];
        assert_eq!(cls.methods.len(), 1);
        assert_eq!(cls.methods[0].name, "DoIt");
        assert!(cls.methods[0].block.is_some());
    }

    #[test]
    fn test_parse_class_with_inline_constructor_body() {
        let source = "program T; type TFoo = class constructor Create; begin end; end; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let cls = &program.block.classes[0];
        assert_eq!(cls.methods.len(), 1);
        assert_eq!(cls.methods[0].name, "Create");
        assert!(cls.methods[0].is_constructor);
        assert!(cls.methods[0].block.is_some());
    }

    #[test]
    fn test_parse_class_without_inline_body_keeps_block_none() {
        // Regression: class decls without inline bodies must still parse, with
        // block: None on each method.
        let source = "program T; type TFoo = class function GetValue: integer; end; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let cls = &program.block.classes[0];
        assert_eq!(cls.methods.len(), 1);
        assert!(
            cls.methods[0].block.is_none(),
            "signature-only decl must not populate block"
        );
    }

    #[test]
    fn test_parse_class_with_field_and_method_body() {
        // Mixed: a field declaration followed by a method with an inline body.
        let source = "program T; type TFoo = class X: integer; function GetX: integer; begin GetX := X end; end; begin end.";
        let mut parser = Parser::new(source);
        let program = parser.parse_program().expect("parse should succeed");
        let cls = &program.block.classes[0];
        assert_eq!(cls.name, "TFoo");
        assert_eq!(cls.fields.len(), 1);
        assert_eq!(cls.fields[0].name, "X");
        assert_eq!(cls.methods.len(), 1);
        assert_eq!(cls.methods[0].name, "GetX");
        assert!(cls.methods[0].block.is_some());
    }
}
