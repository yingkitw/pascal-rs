//! Procedure/function implementation heads and parameter lists.

use crate::ParseError;
use crate::ast::{
    Block, FieldVisibility, FunctionDecl, Parameter, ProcedureDecl, SimpleType, Type,
};
use crate::parser::{ParseResult, Parser};
use crate::tokens::Token;

impl<'a> Parser<'a> {
    /// Parse procedure declaration (after 'procedure' keyword consumed)
    /// Consume `.Method` after an implementation-head identifier, returning
    /// the qualified name `Class.Method`. No-op when the next token is not a
    /// dot (plain procedures/functions).
    fn parse_qualified_name_suffix(&mut self, head: String) -> ParseResult<String> {
        if !self.check(Token::Dot) {
            return Ok(head);
        }
        self.advance();
        match self.peek() {
            Some(Token::Identifier(method)) => {
                let method = method.clone();
                self.advance();
                Ok(format!("{head}.{method}"))
            }
            _ => Err(ParseError::UnexpectedToken(
                "expected method name after `.`".to_string(),
            )),
        }
    }
    pub fn parse_procedure_decl(&mut self) -> ParseResult<ProcedureDecl> {
        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected procedure name".to_string(),
                ));
            }
        };

        // Qualified method implementation head: `procedure TClass.Method(...)`
        // (Delphi/Lazarus style, as used by stdlib/Classes.pas). Keep the
        // qualified head as the procedure name.
        let name = self.parse_qualified_name_suffix(name)?;

        let parameters = self.parse_parameters()?;
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Var, Token::Begin, Token::Forward],
        );

        // Check for forward declaration
        if self.check(Token::Forward) {
            self.advance();
            self.consume_or_skip(
                Token::Semicolon,
                &[Token::Procedure, Token::Function, Token::Begin],
            );
            return Ok(ProcedureDecl {
                name,
                parameters,
                block: Block::empty(),
                visibility: FieldVisibility::Public,
                is_external: false,
                external_name: None,
                is_inline: false,
                is_forward: true,
                is_class_method: false,
                is_virtual: false,
                is_override: false,
                is_overload: false,
            });
        }

        let block = self.parse_block()?;
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Procedure, Token::Function, Token::Begin],
        );

        Ok(ProcedureDecl {
            name,
            parameters,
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
        })
    }

    /// Parse function declaration (after 'function' keyword consumed)
    /// Parse function declaration (after 'function' keyword consumed)
    pub fn parse_function_decl(&mut self) -> ParseResult<FunctionDecl> {
        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected function name".to_string(),
                ));
            }
        };

        // Qualified method implementation head (see parse_procedure_decl).
        let name = self.parse_qualified_name_suffix(name)?;

        let parameters = self.parse_parameters()?;

        // Parse return type: ': type'
        self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::Begin]);
        let return_type = self
            .parse_type()
            .unwrap_or(Type::Simple(SimpleType::Integer));
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Var, Token::Begin, Token::Forward],
        );

        // Check for forward declaration
        if self.check(Token::Forward) {
            self.advance();
            self.consume_or_skip(
                Token::Semicolon,
                &[Token::Procedure, Token::Function, Token::Begin],
            );
            return Ok(FunctionDecl {
                name,
                parameters,
                return_type,
                block: Block::empty(),
                visibility: FieldVisibility::Public,
                is_external: false,
                external_name: None,
                is_inline: false,
                is_forward: true,
                is_class_method: false,
                is_virtual: false,
                is_override: false,
                is_overload: false,
            });
        }

        let block = self.parse_block()?;
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Procedure, Token::Function, Token::Begin],
        );

        Ok(FunctionDecl {
            name,
            parameters,
            return_type,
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
        })
    }

    /// Parse parameter list: (a, b: integer; c: real) or empty
    /// Parse parameter list: (a, b: integer; c: real) or empty
    pub(super) fn parse_parameters(&mut self) -> ParseResult<Vec<Parameter>> {
        let mut params = vec![];

        if !self.check(Token::LeftParen) {
            return Ok(params);
        }
        self.advance(); // consume '('

        if self.check(Token::RightParen) {
            self.advance();
            return Ok(params);
        }

        loop {
            let is_var = if self.check(Token::Var) {
                self.advance();
                true
            } else {
                false
            };

            let is_const = if self.check(Token::Const) {
                self.advance();
                true
            } else {
                false
            };

            // Collect comma-separated parameter names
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

            // Parse ': type'
            self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::RightParen]);
            let param_type = self
                .parse_type()
                .unwrap_or(Type::Simple(SimpleType::Integer));

            for name in names {
                params.push(Parameter {
                    name,
                    param_type: param_type.clone(),
                    is_var,
                    is_const,
                    is_out: false,
                    default_value: None,
                });
            }

            if self.check(Token::Semicolon) {
                self.advance();
            } else {
                break;
            }
        }

        self.consume_or_skip(
            Token::RightParen,
            &[Token::Semicolon, Token::Colon, Token::Begin],
        );
        Ok(params)
    }
}
