//! Class declarations, methods, and property declarations.

use crate::ParseError;
use crate::ast::{
    Block, ClassDecl, FieldDecl, FieldVisibility, MethodDecl, PropertyDecl, SimpleType, Type,
};
use crate::parser::{ParseResult, Parser};
use crate::tokens::Token;

impl<'a> Parser<'a> {
    /// Parse class declaration: class(Parent) ... end
    /// Supports visibility sections, constructor/destructor, virtual/override/abstract,
    /// and property declarations using proper Pascal syntax.
    pub(super) fn parse_class_decl(&mut self) -> ParseResult<ClassDecl> {
        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected class name".to_string(),
                ));
            }
        };

        // Parse '= class' (the '=' was already consumed by the type section parser)
        // The 'class' keyword was already consumed before calling this method

        // Parse optional ancestor list: (TParent, IInterface, ...)
        // Identifiers matching a known interface name go to `interfaces`;
        // the first non-interface identifier is the parent class.
        let mut parent = None;
        let mut iface_list = vec![];
        if self.check(Token::LeftParen) {
            self.advance();
            while let Some(Token::Identifier(n)) = self.peek() {
                let n = n.clone();
                self.advance();
                if self.is_known_interface(&n) {
                    iface_list.push(n);
                } else if parent.is_none() {
                    parent = Some(n);
                } else {
                    iface_list.push(n);
                }
                if !self.check(Token::Comma) {
                    break;
                }
                self.advance();
            }
            self.consume_or_skip(
                Token::RightParen,
                &[
                    Token::End,
                    Token::Private,
                    Token::Public,
                    Token::Protected,
                    Token::Published,
                ],
            );
        }

        let mut fields = vec![];
        let mut methods = vec![];
        let mut properties = vec![];
        let mut current_visibility = FieldVisibility::Public;
        let is_abstract_class = false;

        self.parse_class_body(
            &mut fields,
            &mut methods,
            &mut properties,
            &mut current_visibility,
        )?;

        self.consume_or_skip(Token::End, &[Token::Semicolon]);

        Ok(ClassDecl {
            name,
            parent,
            interfaces: iface_list,
            fields,
            methods,
            properties,
            visibility: FieldVisibility::Public,
            is_abstract: is_abstract_class,
            is_sealed: false,
        })
    }

    /// Parse a method declaration inside a class (name + params, no return type yet for function)
    /// Parse a method declaration inside a class (name + params, no return type yet for function)
    fn parse_class_method(
        &mut self,
        visibility: FieldVisibility,
        is_constructor: bool,
        is_destructor: bool,
    ) -> ParseResult<MethodDecl> {
        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected method name".to_string(),
                ));
            }
        };

        let params = self.parse_parameters()?;

        // For constructor/destructor, consume semicolon and modifiers here
        if is_constructor || is_destructor {
            self.consume_or_skip(
                Token::Semicolon,
                &[
                    Token::End,
                    Token::Private,
                    Token::Public,
                    Token::Protected,
                    Token::Published,
                    Token::Function,
                    Token::Procedure,
                    Token::Constructor,
                    Token::Destructor,
                    Token::Property,
                ],
            );
            let mut method = MethodDecl {
                name,
                parameters: params,
                return_type: None,
                block: None,
                visibility,
                is_class_method: false,
                is_virtual: false,
                is_abstract: false,
                is_override: false,
                is_overload: false,
                is_static: false,
                is_constructor,
                is_destructor,
            };
            self.parse_method_modifiers(&mut method);
            return Ok(method);
        }

        Ok(MethodDecl {
            name,
            parameters: params,
            return_type: None,
            block: None,
            visibility,
            is_class_method: false,
            is_virtual: false,
            is_abstract: false,
            is_override: false,
            is_overload: false,
            is_static: false,
            is_constructor: false,
            is_destructor: false,
        })
    }

    /// Parse an optional inline method body. Detects a `begin` immediately
    /// after the method signature + modifiers; if present, parses a full
    /// Block (which itself starts by trying to consume `begin ... end`).
    ///
    /// Consumes an optional trailing `;` after the body's `end` so the
    /// outer class-body loop can continue cleanly.
    ///
    /// The AST (`MethodDecl.block`) already supports this — the interpreter
    /// does not yet dispatch method invocations, so inline bodies are parsed
    /// but not executed. This change unlocks the AST shape so that future
    /// interpreter work can proceed incrementally.
    /// Like `parse_class_decl`, but does NOT consume a class name from the
    /// input — the caller already knows it (type-section case:
    /// `type TFoo = class ...`). The returned ClassDecl has an empty
    /// `name` field that the caller fills in.
    /// Parse an optional inline method body. Detects a `begin` immediately
    /// after the method signature + modifiers; if present, parses a full
    /// Block (which itself starts by trying to consume `begin ... end`).
    ///
    /// Consumes an optional trailing `;` after the body's `end` so the
    /// outer class-body loop can continue cleanly.
    ///
    /// The AST (`MethodDecl.block`) already supports this — the interpreter
    /// does not yet dispatch method invocations, so inline bodies are parsed
    /// but not executed. This change unlocks the AST shape so that future
    /// interpreter work can proceed incrementally.
    /// Like `parse_class_decl`, but does NOT consume a class name from the
    /// input — the caller already knows it (type-section case:
    /// `type TFoo = class ...`). The returned ClassDecl has an empty
    /// `name` field that the caller fills in.
    pub(super) fn parse_class_decl_after_keyword(&mut self) -> ParseResult<ClassDecl> {
        // Skip the optional ancestor list: (TParent, IInterface, ...)
        // Identifiers matching a known interface name go to `interfaces`;
        // the first non-interface identifier is the parent class.
        let mut parent = None;
        let mut iface_list = vec![];
        if self.check(Token::LeftParen) {
            self.advance();
            while let Some(Token::Identifier(n)) = self.peek() {
                let n = n.clone();
                self.advance();
                if self.is_known_interface(&n) {
                    iface_list.push(n);
                } else if parent.is_none() {
                    parent = Some(n);
                } else {
                    iface_list.push(n);
                }
                if !self.check(Token::Comma) {
                    break;
                }
                self.advance();
            }
            self.consume_or_skip(
                Token::RightParen,
                &[
                    Token::End,
                    Token::Private,
                    Token::Public,
                    Token::Protected,
                    Token::Published,
                ],
            );
        }

        let mut fields = vec![];
        let mut methods = vec![];
        let mut properties = vec![];
        let mut current_visibility = FieldVisibility::Public;
        let is_abstract_class = false;

        self.parse_class_body(
            &mut fields,
            &mut methods,
            &mut properties,
            &mut current_visibility,
        )?;

        self.consume_or_skip(Token::End, &[Token::Semicolon]);

        Ok(ClassDecl {
            name: String::new(),
            parent,
            interfaces: iface_list,
            fields,
            methods,
            properties,
            visibility: FieldVisibility::Public,
            is_abstract: is_abstract_class,
            is_sealed: false,
        })
    }

    /// Shared class-body parsing. Both `parse_class_decl` (block-level)
    /// and `parse_class_decl_after_keyword` (type-section) call this.
    /// Shared class-body parsing. Both `parse_class_decl` (block-level)
    /// and `parse_class_decl_after_keyword` (type-section) call this.
    fn parse_class_body(
        &mut self,
        fields: &mut Vec<FieldDecl>,
        methods: &mut Vec<MethodDecl>,
        properties: &mut Vec<crate::ast::PropertyDecl>,
        current_visibility: &mut FieldVisibility,
    ) -> ParseResult<()> {
        while !self.check(Token::End) && self.peek().is_some() {
            match self.peek() {
                // Visibility sections
                Some(Token::Private) => {
                    self.advance();
                    *current_visibility = FieldVisibility::Private;
                }
                Some(Token::Protected) => {
                    self.advance();
                    *current_visibility = FieldVisibility::Protected;
                }
                Some(Token::Public) => {
                    self.advance();
                    *current_visibility = FieldVisibility::Public;
                }
                Some(Token::Published) => {
                    self.advance();
                    *current_visibility = FieldVisibility::Published;
                }
                // Constructor
                Some(Token::Constructor) => {
                    self.advance();
                    let mut method =
                        self.parse_class_method(current_visibility.clone(), true, false)?;
                    method.block = self.parse_optional_method_body()?;
                    methods.push(method);
                }
                // Destructor
                Some(Token::Destructor) => {
                    self.advance();
                    let mut method =
                        self.parse_class_method(current_visibility.clone(), false, true)?;
                    method.block = self.parse_optional_method_body()?;
                    methods.push(method);
                }
                // Function method
                Some(Token::Function) => {
                    self.advance();
                    let mut method =
                        self.parse_class_method(current_visibility.clone(), false, false)?;
                    // Parse return type
                    self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::End]);
                    let return_type = self
                        .parse_type()
                        .unwrap_or(Type::Simple(SimpleType::Integer));
                    method.return_type = Some(return_type);
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[
                            Token::End,
                            Token::Private,
                            Token::Public,
                            Token::Protected,
                            Token::Published,
                            Token::Function,
                            Token::Procedure,
                            Token::Constructor,
                            Token::Destructor,
                            Token::Property,
                        ],
                    );
                    // Parse method modifiers after semicolon
                    self.parse_method_modifiers(&mut method);
                    // Optional inline body
                    method.block = self.parse_optional_method_body()?;
                    methods.push(method);
                }
                // Procedure method
                Some(Token::Procedure) => {
                    self.advance();
                    let mut method =
                        self.parse_class_method(current_visibility.clone(), false, false)?;
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[
                            Token::End,
                            Token::Private,
                            Token::Public,
                            Token::Protected,
                            Token::Published,
                            Token::Function,
                            Token::Procedure,
                            Token::Constructor,
                            Token::Destructor,
                            Token::Property,
                        ],
                    );
                    self.parse_method_modifiers(&mut method);
                    // Optional inline body
                    method.block = self.parse_optional_method_body()?;
                    methods.push(method);
                }
                // Property
                Some(Token::Property) => {
                    self.advance();
                    if let Ok(prop) = self.parse_property_decl(current_visibility.clone()) {
                        properties.push(prop);
                    }
                }
                // Field declarations (identifier: type)
                Some(Token::Identifier(_)) => {
                    let mut names = vec![];
                    loop {
                        if let Some(Token::Identifier(fname)) = self.current_token.take() {
                            names.push(fname);
                            self.advance();
                        }
                        if self.check(Token::Comma) {
                            self.advance();
                        } else {
                            break;
                        }
                    }
                    self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::End]);
                    let field_type = self
                        .parse_type()
                        .unwrap_or(Type::Simple(SimpleType::Integer));
                    for fname in names {
                        fields.push(FieldDecl {
                            name: fname,
                            field_type: field_type.clone(),
                            visibility: current_visibility.clone(),
                        });
                    }
                    self.consume_or_skip(
                        Token::Semicolon,
                        &[
                            Token::End,
                            Token::Private,
                            Token::Public,
                            Token::Protected,
                            Token::Published,
                        ],
                    );
                }
                _ => break,
            }
        }
        Ok(())
    }

    /// Parse an optional inline method body. Detects a `begin` immediately
    /// after the method signature + modifiers; if present, parses a full
    /// Block (which itself starts by trying to consume `begin ... end`).
    ///
    /// Consumes an optional trailing `;` after the body's `end` so the
    /// outer class-body loop can continue cleanly.
    ///
    /// The AST (`MethodDecl.block`) already supports this — the interpreter
    /// does not yet dispatch method invocations, so inline bodies are parsed
    /// but not executed. This change unlocks the AST shape so that future
    /// interpreter work can proceed incrementally.
    /// Parse an optional inline method body. Detects a `begin` immediately
    /// after the method signature + modifiers; if present, parses a full
    /// Block (which itself starts by trying to consume `begin ... end`).
    ///
    /// Consumes an optional trailing `;` after the body's `end` so the
    /// outer class-body loop can continue cleanly.
    ///
    /// The AST (`MethodDecl.block`) already supports this — the interpreter
    /// does not yet dispatch method invocations, so inline bodies are parsed
    /// but not executed. This change unlocks the AST shape so that future
    /// interpreter work can proceed incrementally.
    fn parse_optional_method_body(&mut self) -> ParseResult<Option<Block>> {
        if self.check(Token::Begin) {
            let block = self.parse_block()?;
            // Optional trailing semicolon after the method body's `end`.
            if self.check(Token::Semicolon) {
                self.advance();
            }
            Ok(Some(block))
        } else {
            Ok(None)
        }
    }

    /// Parse method modifiers: virtual; override; abstract; overload; static;
    /// Parse method modifiers: virtual; override; abstract; overload; static;
    fn parse_method_modifiers(&mut self, method: &mut MethodDecl) {
        loop {
            match self.peek() {
                Some(Token::Virtual) => {
                    self.advance();
                    method.is_virtual = true;
                    if self.check(Token::Semicolon) {
                        self.advance();
                    }
                }
                Some(Token::Override) => {
                    self.advance();
                    method.is_override = true;
                    if self.check(Token::Semicolon) {
                        self.advance();
                    }
                }
                Some(Token::Abstract) => {
                    self.advance();
                    method.is_abstract = true;
                    method.is_virtual = true;
                    if self.check(Token::Semicolon) {
                        self.advance();
                    }
                }
                Some(Token::Identifier(s)) if s == "overload" => {
                    self.advance();
                    method.is_overload = true;
                    if self.check(Token::Semicolon) {
                        self.advance();
                    }
                }
                Some(Token::Identifier(s)) if s == "static" => {
                    self.advance();
                    method.is_static = true;
                    if self.check(Token::Semicolon) {
                        self.advance();
                    }
                }
                _ => break,
            }
        }
    }

    /// Parse property declaration: property Name: Type read GetName write SetName;
    /// Parse property declaration: property Name: Type read GetName write SetName;
    fn parse_property_decl(&mut self, visibility: FieldVisibility) -> ParseResult<PropertyDecl> {
        use crate::ast::MethodSpecifier;

        let name = match self.peek() {
            Some(Token::Identifier(n)) => {
                let n = n.clone();
                self.advance();
                n
            }
            _ => {
                return Err(ParseError::UnexpectedToken(
                    "expected property name".to_string(),
                ));
            }
        };

        // Indexed property: `property Items[Index: Integer]: string read ...`
        let mut is_indexed = false;
        let mut index_parameters = vec![];
        if self.check(Token::LeftBracket) {
            self.advance();
            is_indexed = true;
            while let Some(Token::Identifier(n)) = self.peek() {
                let pname = n.clone();
                self.advance();
                self.consume_or_skip(
                    Token::Colon,
                    &[Token::RightBracket, Token::Comma, Token::Semicolon],
                );
                let ptype = self
                    .parse_type()
                    .unwrap_or(Type::Simple(SimpleType::Integer));
                index_parameters.push(crate::ast::Parameter {
                    name: pname,
                    param_type: ptype,
                    is_var: false,
                    is_const: false,
                    is_out: false,
                    default_value: None,
                });
                if self.check(Token::Comma) || self.check(Token::Semicolon) {
                    self.advance();
                } else {
                    break;
                }
            }
            self.consume_or_skip(Token::RightBracket, &[Token::Colon]);
        }

        self.consume_or_skip(Token::Colon, &[Token::Semicolon, Token::End]);
        let property_type = self
            .parse_type()
            .unwrap_or(Type::Simple(SimpleType::Integer));

        let mut read_specifier = None;
        let mut write_specifier = None;
        let default_value = None;

        // Parse read/write/default specifiers (`read`/`write` are keyword
        // tokens, not identifiers).
        loop {
            match self.peek() {
                Some(Token::Read) => {
                    self.advance();
                    if let Some(Token::Identifier(getter)) = self.peek() {
                        let getter = getter.clone();
                        self.advance();
                        read_specifier = Some(MethodSpecifier::Field(getter));
                    }
                }
                Some(Token::Write) => {
                    self.advance();
                    if let Some(Token::Identifier(setter)) = self.peek() {
                        let setter = setter.clone();
                        self.advance();
                        write_specifier = Some(MethodSpecifier::Method(setter));
                    }
                }
                Some(Token::Identifier(s)) if s == "default" => {
                    self.advance();
                    // Skip default value for now
                }
                _ => break,
            }
        }

        self.consume_or_skip(
            Token::Semicolon,
            &[
                Token::End,
                Token::Private,
                Token::Public,
                Token::Protected,
                Token::Published,
                Token::Property,
            ],
        );

        Ok(PropertyDecl {
            name,
            property_type,
            read_specifier,
            write_specifier,
            stored_field: None,
            default_value,
            visibility,
            is_indexed,
            index_parameters,
        })
    }
}
