//! Program, unit, uses-clause, and interface/implementation-section parsing.

use crate::ParseError;
use crate::ast::{
    Block, ConstDecl, FieldVisibility, FunctionDecl, ProcedureDecl, SimpleType, Type, TypeDecl,
    Unit, UnitImplementation, UnitInterface, VariableDecl,
};
use crate::parser::{ParseResult, Parser};
use crate::tokens::Token;

impl<'a> Parser<'a> {
    /// Parse a complete program
    pub fn parse_program(&mut self) -> ParseResult<crate::ast::Program> {
        let name = self.parse_program_header()?;
        let uses = self.parse_uses_clause()?;
        let block = self.parse_block()?;

        // Expect final period
        self.consume(Token::Dot)?;

        Ok(crate::ast::Program { name, uses, block })
    }

    /// Parse a complete unit
    /// Parse a complete unit
    pub fn parse_unit(&mut self) -> ParseResult<Unit> {
        let name = self.parse_unit_header()?;
        let interface = self.parse_interface_section()?;
        let implementation = self.parse_implementation_section()?;

        // Expect final period
        self.consume(Token::Dot)?;

        Ok(Unit {
            name,
            uses: interface.uses.clone(),
            interface,
            implementation,
        })
    }

    /// Parse program header: program Name;
    /// Parse program header: program Name;
    pub(super) fn parse_program_header(&mut self) -> ParseResult<String> {
        self.consume(Token::Program)?;

        let name = match self.peek() {
            Some(Token::Identifier(_)) => {
                if let Some(Token::Identifier(name)) = self.current_token.take() {
                    self.advance();
                    name
                } else {
                    unreachable!()
                }
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected program name".to_string(),
                ));
            }
        };

        self.consume_or_skip(Token::Semicolon, &[Token::Var, Token::Begin, Token::Uses]);
        Ok(name)
    }

    /// Parse unit header: unit UnitName;
    /// Parse unit header: unit UnitName;
    fn parse_unit_header(&mut self) -> ParseResult<String> {
        self.consume(Token::Unit)?;

        let name = match self.peek() {
            Some(Token::Identifier(_)) => {
                if let Some(Token::Identifier(name)) = self.current_token.take() {
                    self.advance();
                    name
                } else {
                    unreachable!()
                }
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected unit name".to_string(),
                ));
            }
        };

        self.consume_or_skip(Token::Semicolon, &[Token::Interface, Token::Uses]);
        Ok(name)
    }

    /// Parse uses clause: uses Unit1, Unit2;
    /// Parse uses clause: uses Unit1, Unit2;
    pub fn parse_uses_clause(&mut self) -> ParseResult<Vec<String>> {
        let mut uses = Vec::new();

        if self.check(Token::Uses) {
            self.advance();

            while let Some(Token::Identifier(name)) = self.current_token.take() {
                uses.push(name);
                self.advance();

                match self.peek() {
                    Some(Token::Comma) => {
                        self.advance();
                    }
                    Some(Token::Semicolon) => {
                        self.advance();
                        break;
                    }
                    _ => break,
                }
            }
        }

        Ok(uses)
    }

    /// Parse a block (declarations + compound statement)
    /// Declaration sections (const, type, var, function, procedure) can appear in any order.
    /// Whether `name` matches an interface declared earlier in this parse.
    pub(super) fn is_known_interface(&self, name: &str) -> bool {
        self.interface_names
            .iter()
            .any(|i| i.eq_ignore_ascii_case(name))
    }

    /// Parse an interface declaration body after `IFoo = interface`.
    /// The interface name was already consumed by the type-section loop.
    /// Syntax: `[ ( ParentIface ) ] method-sigs... end`
    /// Method signatures have no bodies: `procedure P(x: T);` / `function F: T;`
    /// Parse an interface declaration body after `IFoo = interface`.
    /// The interface name was already consumed by the type-section loop.
    /// Syntax: `[ ( ParentIface ) ] method-sigs... end`
    /// Method signatures have no bodies: `procedure P(x: T);` / `function F: T;`
    pub(super) fn parse_interface_decl_after_keyword(
        &mut self,
    ) -> ParseResult<crate::ast::InterfaceDecl> {
        use crate::ast::{FieldVisibility, InterfaceDecl, MethodDecl};

        let mut parent = None;
        if self.check(Token::LeftParen) {
            self.advance();
            if let Some(Token::Identifier(n)) = self.peek() {
                parent = Some(n.clone());
                self.advance();
            }
            self.consume_or_skip(Token::RightParen, &[Token::End]);
        }

        let mut methods = vec![];
        loop {
            match self.peek() {
                Some(Token::End) => {
                    self.advance();
                    break;
                }
                Some(Token::Procedure) | Some(Token::Function) => {
                    let is_function = matches!(self.peek(), Some(Token::Function));
                    self.advance();
                    let mname = match self.peek() {
                        Some(Token::Identifier(n)) => {
                            let n = n.clone();
                            self.advance();
                            n
                        }
                        _ => {
                            return Err(ParseError::UnexpectedToken(
                                "expected interface method name".to_string(),
                            ));
                        }
                    };
                    let params = self.parse_parameters()?;
                    let return_type = if is_function && self.check(Token::Colon) {
                        self.advance();
                        Some(self.parse_type()?)
                    } else {
                        None
                    };
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[Token::End, Token::Procedure, Token::Function],
                    );
                    methods.push(MethodDecl {
                        name: mname,
                        parameters: params,
                        return_type,
                        block: None,
                        visibility: FieldVisibility::Public,
                        is_class_method: false,
                        is_virtual: true,
                        is_abstract: true,
                        is_override: false,
                        is_overload: false,
                        is_static: false,
                        is_constructor: false,
                        is_destructor: false,
                    });
                }
                _ => {
                    // Skip stray tokens to avoid infinite loops.
                    self.advance();
                }
            }
        }

        // The interface name was consumed by the type-section loop as `name`;
        // the caller assigns it (mirrors parse_class_decl_after_keyword usage).
        Ok(InterfaceDecl {
            name: String::new(),
            parent,
            methods,
            properties: vec![],
            visibility: FieldVisibility::Public,
        })
    }

    /// Parse interface section
    /// Parse interface section
    fn parse_interface_section(&mut self) -> ParseResult<UnitInterface> {
        self.consume(Token::Interface)?;

        let uses = self.parse_uses_clause()?;

        let mut types = vec![];
        let mut constants = vec![];
        let mut variables = vec![];
        let mut procedures = vec![];
        let mut functions = vec![];
        let mut classes = vec![];
        let interfaces = vec![];

        loop {
            match self.peek() {
                Some(Token::Type) => {
                    self.advance();
                    while let Some(Token::Identifier(name)) = self.peek() {
                        let name = name.clone();
                        self.advance();
                        let type_parameters = self.parse_type_parameters()?;
                        self.consume_or_skip(
                            Token::Equal,
                            &[
                                Token::Var,
                                Token::Procedure,
                                Token::Function,
                                Token::Implementation,
                            ],
                        );

                        self.generic_params =
                            type_parameters.iter().map(|p| p.name.clone()).collect();

                        if let Ok(type_def) = self.parse_type() {
                            types.push(TypeDecl {
                                name,
                                type_definition: type_def,
                                visibility: FieldVisibility::Public,
                                type_parameters,
                            });
                        }

                        self.generic_params.clear();
                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Implementation],
                        );
                    }
                }
                Some(Token::Const) => {
                    self.advance();
                    while let Some(Token::Identifier(name)) = self.peek() {
                        let name = name.clone();
                        self.advance();
                        self.consume_or_skip(
                            Token::Equal,
                            &[
                                Token::Var,
                                Token::Procedure,
                                Token::Function,
                                Token::Implementation,
                            ],
                        );

                        if let Some(literal) = self.parse_const_value()? {
                            constants.push(ConstDecl {
                                name,
                                value: literal,
                                visibility: FieldVisibility::Public,
                            });
                        }

                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Implementation],
                        );
                    }
                }
                Some(Token::Var) => {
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
                        self.consume_or_skip(
                            Token::Colon,
                            &[Token::Procedure, Token::Function, Token::Implementation],
                        );

                        let var_type = self
                            .parse_type()
                            .unwrap_or(Type::Simple(SimpleType::Integer));

                        for name in names {
                            variables.push(VariableDecl {
                                name,
                                variable_type: var_type.clone(),
                                initial_value: None,
                                visibility: FieldVisibility::Public,
                                is_absolute: false,
                                absolute_address: None,
                            });
                        }

                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Implementation],
                        );
                    }
                }
                Some(Token::Procedure) => {
                    self.advance();
                    let proc = self.parse_procedure_decl_interface()?;
                    procedures.push(proc);
                }
                Some(Token::Function) => {
                    self.advance();
                    let func = self.parse_function_decl_interface()?;
                    functions.push(func);
                }
                Some(Token::Class) => {
                    self.advance();
                    if let Ok(class) = self.parse_class_decl() {
                        classes.push(class);
                    }
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[Token::Procedure, Token::Function, Token::Implementation],
                    );
                }
                Some(Token::Implementation) => {
                    break;
                }
                _ => {
                    break;
                }
            }
        }

        Ok(UnitInterface {
            uses,
            types,
            constants,
            variables,
            procedures,
            functions,
            classes,
            interfaces,
        })
    }

    /// Parse procedure declaration in interface (forward declaration)
    /// Parse procedure declaration in interface (forward declaration)
    fn parse_procedure_decl_interface(&mut self) -> ParseResult<ProcedureDecl> {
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

        let parameters = self.parse_parameters()?;
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Procedure, Token::Function, Token::Implementation],
        );

        Ok(ProcedureDecl {
            name,
            parameters,
            block: Block::empty(),
            visibility: FieldVisibility::Public,
            is_external: false,
            external_name: None,
            is_inline: false,
            is_forward: true, // Interface declarations are forward
            is_class_method: false,
            is_virtual: false,
            is_override: false,
            is_overload: false,
        })
    }

    /// Parse function declaration in interface (forward declaration)
    /// Parse function declaration in interface (forward declaration)
    fn parse_function_decl_interface(&mut self) -> ParseResult<FunctionDecl> {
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

        let parameters = self.parse_parameters()?;

        // Parse return type: ': type'
        self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::Implementation]);
        let return_type = self
            .parse_type()
            .unwrap_or(Type::Simple(SimpleType::Integer));
        self.consume_or_skip(
            Token::Semicolon,
            &[Token::Procedure, Token::Function, Token::Implementation],
        );

        Ok(FunctionDecl {
            name,
            parameters,
            return_type,
            block: Block::empty(),
            visibility: FieldVisibility::Public,
            is_external: false,
            external_name: None,
            is_inline: false,
            is_forward: true, // Interface declarations are forward
            is_class_method: false,
            is_virtual: false,
            is_override: false,
            is_overload: false,
        })
    }

    /// Parse implementation section
    /// Parse implementation section
    fn parse_implementation_section(&mut self) -> ParseResult<UnitImplementation> {
        self.consume(Token::Implementation)?;

        let uses = self.parse_uses_clause()?;

        let mut types = vec![];
        let mut constants = vec![];
        let mut variables = vec![];
        let mut procedures = vec![];
        let mut functions = vec![];
        let mut classes = vec![];
        let interfaces = vec![];

        let mut initialization = None;
        let mut finalization = None;

        loop {
            match self.peek() {
                Some(Token::Type) => {
                    self.advance();
                    while let Some(Token::Identifier(name)) = self.peek() {
                        let name = name.clone();
                        self.advance();
                        let type_parameters = self.parse_type_parameters()?;
                        self.consume_or_skip(
                            Token::Equal,
                            &[Token::Var, Token::Procedure, Token::Function, Token::Begin],
                        );

                        self.generic_params =
                            type_parameters.iter().map(|p| p.name.clone()).collect();

                        if let Ok(type_def) = self.parse_type() {
                            types.push(TypeDecl {
                                name,
                                type_definition: type_def,
                                visibility: FieldVisibility::Private,
                                type_parameters,
                            });
                        }

                        self.generic_params.clear();
                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Begin],
                        );
                    }
                }
                Some(Token::Const) => {
                    self.advance();
                    while let Some(Token::Identifier(name)) = self.peek() {
                        let name = name.clone();
                        self.advance();
                        self.consume_or_skip(
                            Token::Equal,
                            &[Token::Var, Token::Procedure, Token::Function, Token::Begin],
                        );

                        if let Some(literal) = self.parse_const_value()? {
                            constants.push(ConstDecl {
                                name,
                                value: literal,
                                visibility: FieldVisibility::Private,
                            });
                        }

                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Begin],
                        );
                    }
                }
                Some(Token::Var) => {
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
                        self.consume_or_skip(
                            Token::Colon,
                            &[Token::Procedure, Token::Function, Token::Begin],
                        );

                        let var_type = self
                            .parse_type()
                            .unwrap_or(Type::Simple(SimpleType::Integer));

                        for name in names {
                            variables.push(VariableDecl {
                                name,
                                variable_type: var_type.clone(),
                                initial_value: None,
                                visibility: FieldVisibility::Private,
                                is_absolute: false,
                                absolute_address: None,
                            });
                        }

                        self.consume_or_skip(
                            Token::Semicolon,
                            &[Token::Procedure, Token::Function, Token::Begin],
                        );
                    }
                }
                Some(Token::Procedure) => {
                    self.advance();
                    let proc = self.parse_procedure_decl()?;
                    procedures.push(proc);
                }
                Some(Token::Function) => {
                    self.advance();
                    let func = self.parse_function_decl()?;
                    functions.push(func);
                }
                Some(Token::Class) => {
                    self.advance();
                    if let Ok(class) = self.parse_class_decl() {
                        classes.push(class);
                    }
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[Token::Procedure, Token::Function, Token::Begin],
                    );
                }
                Some(Token::Begin) | Some(Token::Initialization) => {
                    // Initialization section (`initialization ... end.` — the
                    // `begin` spelling is accepted for tolerance)
                    self.advance();
                    let mut init_stmts = vec![];
                    while !self.check(Token::End) && self.peek().is_some() {
                        if let Ok(Some(stmt)) = self.parse_statement() {
                            init_stmts.push(stmt);
                        }
                        if self.check(Token::Semicolon) {
                            self.advance();
                        }
                    }
                    self.consume(Token::End)?;
                    initialization = Some(init_stmts);

                    // Check for finalization section
                    if self.check(Token::Finalization) {
                        self.advance();
                        let mut final_stmts = vec![];
                        while !self.check(Token::End) && self.peek().is_some() {
                            if let Ok(Some(stmt)) = self.parse_statement() {
                                final_stmts.push(stmt);
                            }
                            if self.check(Token::Semicolon) {
                                self.advance();
                            }
                        }
                        self.consume(Token::End)?;
                        finalization = Some(final_stmts);
                    }
                    break;
                }
                Some(Token::End) => {
                    // Consume the final 'end' of the unit
                    self.advance();
                    break;
                }
                _ => {
                    break;
                }
            }
        }

        Ok(UnitImplementation {
            uses,
            types,
            constants,
            variables,
            procedures,
            functions,
            classes,
            interfaces,
            initialization,
            finalization,
        })
    }
}
