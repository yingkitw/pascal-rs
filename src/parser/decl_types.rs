//! Type and generics parsing (type params, constraints, type arguments, types).

use crate::ParseError;
use crate::ast::{FieldVisibility, MethodDecl, SimpleType, Type};
use crate::parser::{ParseResult, Parser};
use crate::tokens::Token;

impl<'a> Parser<'a> {
    /// Parse optional generic type parameters: `<T, U: IGreeter, V: class>`
    /// (returns empty vec if none)
    pub(super) fn parse_type_parameters(&mut self) -> ParseResult<Vec<crate::ast::GenericParam>> {
        let mut params = Vec::new();
        if self.check(Token::LessThan) {
            self.advance();
            loop {
                if let Some(Token::Identifier(name)) = self.peek() {
                    let name = name.clone();
                    self.advance();
                    let constraint = if self.check(Token::Colon) {
                        self.advance();
                        Some(self.parse_generic_constraint()?)
                    } else {
                        None
                    };
                    params.push(crate::ast::GenericParam { name, constraint });
                }
                if self.check(Token::Comma) {
                    self.advance();
                } else {
                    break;
                }
            }
            self.consume_or_skip(Token::GreaterThan, &[Token::Equal, Token::Semicolon]);
        }
        Ok(params)
    }

    /// Parse a generic constraint name: an identifier or the `class` keyword.
    /// Parse a generic constraint name: an identifier or the `class` keyword.
    fn parse_generic_constraint(&mut self) -> ParseResult<String> {
        match self.peek() {
            Some(Token::Identifier(name)) => {
                let name = name.clone();
                self.advance();
                Ok(name)
            }
            Some(Token::Class) => {
                self.advance();
                Ok("class".to_string())
            }
            _ => Err(ParseError::UnexpectedToken(
                "expected generic constraint (identifier or 'class')".to_string(),
            )),
        }
    }

    /// Parse generic type arguments: <Integer, String>
    /// Parse generic type arguments: <Integer, String>
    fn parse_type_arguments(&mut self) -> ParseResult<Vec<Type>> {
        let mut args = Vec::new();
        self.consume_or_skip(Token::LessThan, &[Token::Semicolon]);
        loop {
            if self.check(Token::GreaterThan) {
                break;
            }
            args.push(self.parse_type()?);
            if self.check(Token::Comma) {
                self.advance();
            } else {
                break;
            }
        }
        self.consume_or_skip(Token::GreaterThan, &[Token::Semicolon]);
        Ok(args)
    }

    /// Parse a type
    /// Parse a type
    pub fn parse_type(&mut self) -> ParseResult<Type> {
        Ok(match self.peek() {
            Some(Token::Integer) => {
                self.advance();
                Type::Simple(SimpleType::Integer)
            }
            Some(Token::Real) => {
                self.advance();
                Type::Simple(SimpleType::Real)
            }
            Some(Token::Boolean) => {
                self.advance();
                Type::Simple(SimpleType::Boolean)
            }
            Some(Token::Char) => {
                self.advance();
                Type::Simple(SimpleType::Char)
            }
            Some(Token::String) => {
                self.advance();
                Type::Simple(SimpleType::String)
            }
            Some(Token::Array) => {
                self.advance();
                self.consume_or_skip(Token::LeftBracket, &[Token::Of, Token::Semicolon]);
                // Parse one or more comma-separated ranges: array[1..3, 1..4] of T
                // First range is the outermost dim; subsequent ranges nest inward.
                let mut ranges: Vec<(Option<(i64, i64)>, Type)> = Vec::new();
                loop {
                    let (range, index_type) = self.parse_array_range()?;
                    ranges.push((range, index_type));
                    if self.check(Token::Comma) {
                        self.advance();
                    } else {
                        break;
                    }
                }
                self.consume_or_skip(Token::RightBracket, &[Token::Of, Token::Semicolon]);
                self.consume_or_skip(Token::Of, &[Token::Semicolon]);
                let innermost = Box::new(self.parse_type()?);
                // Nest from innermost outward. The last parsed range is the innermost
                // array; the first parsed range is the outermost array. So iterate in
                // reverse: wrap innermost with the last range, then wrap that with
                // the previous, … ending with the first (outermost) range.
                let mut element_type = innermost;
                for (range, index_type) in ranges.into_iter().rev() {
                    element_type = Box::new(Type::Array {
                        index_type: Box::new(index_type),
                        element_type,
                        range,
                    });
                }
                match *element_type {
                    Type::Array {
                        index_type,
                        element_type,
                        range,
                    } => Type::Array {
                        index_type,
                        element_type,
                        range,
                    },
                    _ => unreachable!("multi-dim parser always produces at least one Array"),
                }
            }
            Some(Token::LeftParen) => {
                self.advance();
                let mut values = vec![];
                loop {
                    if let Some(Token::Identifier(name)) = self.peek() {
                        values.push(name.clone());
                        self.advance();
                    }
                    if self.check(Token::Comma) {
                        self.advance();
                    } else {
                        break;
                    }
                }
                self.consume_or_skip(Token::RightParen, &[Token::Semicolon]);
                Type::Enum { values }
            }
            Some(Token::Record) => {
                self.advance();
                let mut fields = std::collections::HashMap::new();
                let mut methods: Vec<MethodDecl> = Vec::new();

                while !self.check(Token::End) && self.peek().is_some() {
                    match self.peek() {
                        // Method signature (Delphi advanced records). The body
                        // is NOT part of the record declaration — it comes from
                        // a qualified impl head (`procedure TPoint.Init(...);`)
                        // elsewhere in the same block.
                        Some(Token::Procedure) | Some(Token::Function) => {
                            let sig = self.parse_record_method_signature(false)?;
                            methods.push(sig);
                        }
                        // `class operator Add(A, B: TPoint): TPoint;` — Delphi
                        // advanced-record operator overload signature.
                        Some(Token::Class) => {
                            self.advance();
                            if !self.check(Token::Operator) {
                                return Err(ParseError::UnexpectedToken(
                                    "expected 'operator' after 'class' in record body".to_string(),
                                ));
                            }
                            let sig = self.parse_record_method_signature(true)?;
                            methods.push(sig);
                        }
                        Some(Token::Identifier(_)) => {
                            // Collect comma-separated field names
                            let mut names = vec![];
                            loop {
                                if let Some(Token::Identifier(name)) = self.peek() {
                                    let name = name.clone();
                                    self.advance();
                                    names.push(name);
                                }
                                if self.check(Token::Comma) {
                                    self.advance();
                                } else {
                                    break;
                                }
                            }
                            self.consume_or_skip(Token::Colon, &[Token::End, Token::Semicolon]);
                            if let Ok(field_type) = self.parse_type() {
                                for name in names {
                                    fields.insert(name, Box::new(field_type.clone()));
                                }
                            }
                            self.consume_or_skip(Token::Semicolon, &[Token::End]);
                        }
                        _ => break,
                    }
                }

                self.consume_or_skip(Token::End, &[Token::Semicolon]);
                Type::Record {
                    fields,
                    is_packed: false,
                    methods,
                }
            }
            Some(Token::Pointer) => {
                self.advance();
                Type::Pointer(Box::new(self.parse_type()?))
            }
            Some(Token::Caret) => {
                // Pascal pointer-type syntax: ^Integer
                self.advance();
                Type::Pointer(Box::new(self.parse_type()?))
            }
            Some(Token::Class) => {
                // class type — delegate to parse_class_decl but we need a dummy name
                // This is used when parsing: type TFoo = class ... end;
                // The name was already consumed by the type section, so we push it back
                // Actually, parse_type is called after '=' so we see 'class' here.
                // We return a named alias that the caller resolves.
                self.advance();
                // For forward class declaration: type TFoo = class;
                if self.check(Token::Semicolon) {
                    return Ok(Type::Alias {
                        name: "class".to_string(),
                        target_type: Box::new(Type::Simple(SimpleType::Integer)),
                    });
                }
                // Full class — we need to parse the body inline
                // Parse optional parent
                let mut _parent = None;
                if self.check(Token::LeftParen) {
                    self.advance();
                    if let Some(Token::Identifier(n)) = self.peek() {
                        _parent = Some(n.clone());
                        self.advance();
                    }
                    self.consume_or_skip(
                        Token::RightParen,
                        &[Token::End, Token::Private, Token::Public],
                    );
                }
                // Skip the class body for type parsing — consume until 'end'
                let mut depth = 1;
                while depth > 0 && self.peek().is_some() {
                    match self.peek() {
                        Some(Token::End) => {
                            depth -= 1;
                            if depth == 0 {
                                self.advance();
                                break;
                            }
                            self.advance();
                        }
                        Some(Token::Begin) | Some(Token::Record) | Some(Token::Case) => {
                            self.advance();
                            depth += 1;
                        }
                        _ => {
                            self.advance();
                        }
                    }
                }
                Type::Alias {
                    name: "class".to_string(),
                    target_type: Box::new(Type::Simple(SimpleType::Integer)),
                }
            }
            Some(Token::Identifier(name)) => {
                let name = name.clone();
                self.advance();
                if self.generic_params.contains(&name) {
                    // Type parameter reference inside a generic type definition
                    Type::Generic {
                        name,
                        constraints: vec![],
                    }
                } else if self.check(Token::LessThan) {
                    // Generic type instantiation: Name<TypeArg, ...>
                    let type_arguments = self.parse_type_arguments()?;
                    Type::GenericInstance {
                        base_type: name,
                        type_arguments,
                    }
                } else {
                    Type::Alias {
                        name,
                        target_type: Box::new(Type::Simple(SimpleType::Integer)),
                    }
                }
            }
            _ => Type::Simple(SimpleType::Integer), // Default
        })
    }

    /// Parse a method signature inside a record body (Delphi advanced records):
    /// `procedure Name(params);` or `function Name(params): ReturnType;`.
    /// When `is_class_method` is set the signature is a `class operator <Word>`
    /// overload (the keyword pair was already consumed by the caller).
    /// Signature only — no body, no virtual/override (records have no
    /// inheritance). The implementation lives in a qualified impl head.
    fn parse_record_method_signature(&mut self, is_class_method: bool) -> ParseResult<MethodDecl> {
        let is_function = is_class_method || matches!(self.peek(), Some(Token::Function));
        if is_class_method {
            // Caller consumed 'class' and verified 'operator' follows — consume
            // the 'operator' keyword here so the name read below sees `Add`.
            self.advance();
        } else {
            self.advance(); // consume 'procedure' / 'function'
        }

        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected method name after 'procedure'/'function' in record body".to_string(),
                ));
            }
        };

        let parameters = self.parse_parameters()?;

        let mut return_type = None;
        if is_function {
            self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::End]);
            return_type = Some(
                self.parse_type()
                    .unwrap_or(Type::Simple(SimpleType::Integer)),
            );
        }
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::End, Token::Procedure, Token::Function],
        );

        Ok(MethodDecl {
            name,
            parameters,
            return_type,
            block: None,
            visibility: FieldVisibility::Public,
            is_class_method,
            is_virtual: false,
            is_abstract: false,
            is_override: false,
            is_overload: false,
            is_static: false,
            is_constructor: false,
            is_destructor: false,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse_type_src(src: &str) -> Type {
        let mut parser = Parser::new(src);
        parser.parse_type().expect("parse type should succeed")
    }

    #[test]
    fn test_record_with_method_signatures_parses() {
        let src =
            "record X, Y: Integer; procedure Init(AX, AY: Integer); function Sum: Integer; end";
        let Type::Record {
            fields, methods, ..
        } = parse_type_src(src)
        else {
            panic!("expected record type");
        };
        assert_eq!(
            fields.len(),
            2,
            "fields: {:?}",
            fields.keys().collect::<Vec<_>>()
        );
        assert_eq!(methods.len(), 2, "methods: {:?}", methods);
        assert_eq!(methods[0].name, "Init");
        assert_eq!(methods[0].parameters.len(), 2);
        assert!(
            methods[0].return_type.is_none(),
            "procedure has no return type"
        );
        assert_eq!(methods[1].name, "Sum");
        assert_eq!(methods[1].parameters.len(), 0);
        assert!(
            methods[1].return_type.is_some(),
            "function return type missing"
        );
    }

    #[test]
    fn test_plain_record_still_parses_without_methods() {
        let src = "record A, B: Integer; end";
        let Type::Record {
            fields, methods, ..
        } = parse_type_src(src)
        else {
            panic!("expected record type");
        };
        assert_eq!(fields.len(), 2);
        assert!(methods.is_empty());
    }

    #[test]
    fn test_record_with_class_operator_signatures_parses() {
        let src = "record X, Y: Integer; class operator Add(A, B: TPoint): TPoint; class operator Equal(A, B: TPoint): Boolean; end";
        let Type::Record { methods, .. } = parse_type_src(src) else {
            panic!("expected record type");
        };
        assert_eq!(methods.len(), 2, "methods: {methods:?}");
        assert!(methods[0].is_class_method);
        assert_eq!(methods[0].name, "Add");
        assert_eq!(methods[0].parameters.len(), 2);
        assert!(methods[0].return_type.is_some());
        assert!(methods[1].is_class_method);
        assert_eq!(methods[1].name, "Equal");
    }

    #[test]
    fn test_class_operator_impl_head_parses_qualified() {
        let src = r#"
program Op;
type
  TPoint = record
    X, Y: Integer;
    class operator Add(A, B: TPoint): TPoint;
  end;
class operator TPoint.Add(A, B: TPoint): TPoint;
begin
end;
begin
end.
"#;
        let mut parser = Parser::new(src);
        let program = parser.parse_program().expect("parse should succeed");
        assert_eq!(
            program.block.types.len(),
            1,
            "record type must be registered"
        );
        let names: Vec<_> = program
            .block
            .functions
            .iter()
            .map(|f| f.name.as_str())
            .collect();
        assert!(names.contains(&"TPoint.Add"), "functions: {names:?}");
    }
}
