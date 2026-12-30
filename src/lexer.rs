use crate::tokens::Token;
use crate::traits::*;
use logos::Logos;
use thiserror::Error;

/// Represents different types of errors that can occur during lexing
#[derive(Error, Debug, Clone, PartialEq)]
pub enum LexerError {
    /// Invalid token at the given position
    #[error("Invalid token at position {position}")]
    InvalidToken { position: usize },

    /// Unexpected token found
    #[error("Unexpected token: expected {expected}, found {found}")]
    UnexpectedToken { expected: String, found: String },

    /// Unterminated string literal
    #[error("Unterminated string")]
    UnterminatedString,

    /// Invalid numeric literal
    #[error("Invalid numeric literal")]
    InvalidNumber,

    /// End of file reached unexpectedly
    #[error("Unexpected end of file")]
    UnexpectedEof,

    /// Number too large for the target type
    #[error("Number too large for the target type")]
    NumberTooLarge,

    /// Invalid escape sequence in string
    #[error("Invalid escape sequence: {sequence}")]
    InvalidEscapeSequence { sequence: String },

    /// Other lexing error
    #[error("Lexing error: {0}")]
    Other(String),
}

impl From<std::num::ParseIntError> for LexerError {
    fn from(_: std::num::ParseIntError) -> Self {
        LexerError::InvalidNumber
    }
}

impl From<std::num::ParseFloatError> for LexerError {
    fn from(_: std::num::ParseFloatError) -> Self {
        LexerError::InvalidNumber
    }
}

/// The main lexer struct
pub struct Lexer<'a> {
    source: &'a str,
    inner: logos::Lexer<'a, Token>,
}

impl<'a> Lexer<'a> {
    /// Creates a new lexer for the given input string
    pub fn new(input: &'a str) -> Self {
        Self {
            inner: Token::lexer(input),
            source: input,
        }
    }

    /// Returns the current position in the input string
    pub fn position(&self) -> std::ops::Range<usize> {
        self.inner.span()
    }

    /// Returns the current span in the input string
    pub fn current_span(&self) -> std::ops::Range<usize> {
        self.inner.span()
    }

    /// Returns the remaining input as a string slice
    pub fn remaining_input(&self) -> &'a str {
        &self.source[self.inner.span().end..]
    }

    /// Returns the source string
    pub fn source(&self) -> &'a str {
        self.source
    }

    /// Gets the next token from the input, skipping whitespace and comments
    pub fn next_token(&mut self) -> Option<Result<(usize, Token, usize), LexerError>> {
        loop {
            match self.inner.next() {
                Some(Ok(token)) => {
                    let span = self.inner.span();
                    match token {
                        // Skip whitespace and comments
                        Token::Whitespace
                        | Token::LineComment
                        | Token::BlockComment
                        | Token::ParenStarComment => continue,
                        // Handle other tokens
                        _ => return Some(Ok((span.start, token, span.end))),
                    }
                }
                Some(Err(_)) => {
                    let span = self.inner.span();
                    return Some(Err(LexerError::InvalidToken {
                        position: span.start,
                    }));
                }
                None => return None,
            }
        }
    }
}

impl<'a> Lexer<'a> {
    /// Peeks at the next token without consuming it
    pub fn peek_token(&mut self) -> Option<Result<(usize, Token, usize), LexerError>> {
        let mut clone = self.inner.clone();

        loop {
            match clone.next()? {
                Ok(token) => {
                    if !matches!(
                        token,
                        Token::Whitespace
                            | Token::LineComment
                            | Token::BlockComment
                            | Token::ParenStarComment
                    ) {
                        let span = clone.span();
                        // Store the token and its position
                        let result = Ok((span.start, token, span.end));
                        return Some(result);
                    }
                }
                Err(_) => {
                    let span = clone.span();
                    return Some(Err(LexerError::InvalidToken {
                        position: span.start,
                    }));
                }
            }
        }
    }

    pub fn line_column(&self, pos: usize) -> (usize, usize) {
        let mut line = 1;
        let mut column = 1;
        for (i, c) in self.source.chars().enumerate() {
            if i >= pos {
                break;
            }
            if c == '\n' {
                line += 1;
                column = 1;
            } else {
                column += 1;
            }
        }
        (line, column)
    }
}

impl<'a> Iterator for Lexer<'a> {
    type Item = Result<(usize, Token, usize), LexerError>;

    fn next(&mut self) -> Option<Self::Item> {
        self.next_token()
    }
}

// Note: Lexer<'a> doesn't implement LexerCapability directly due to lifetime constraints
// Use MockLexer for trait-based testing instead

impl<'a> TokenValidator for Lexer<'a> {
    type Token = Token;

    fn is_valid_token(&self, _token: &Token, _position: usize) -> bool {
        true
    }

    fn is_valid_sequence(&self, _tokens: &[Token]) -> bool {
        true
    }

    fn validate_token(&self, _token: &Token) -> bool {
        true
    }
}

impl<'a> ErrorReporter for Lexer<'a> {
    fn report_error(&self, error: &LexerError, context: &str) -> String {
        format!("Lexer error in '{}': {}", context, error)
    }

    fn report_warning(&self, message: &str, position: usize) -> String {
        format!("Warning at position {}: {}", position, message)
    }
}

impl<'a> TokenStream for Lexer<'a> {
    type Token = Token;

    fn token_iter(
        &mut self,
    ) -> Box<dyn Iterator<Item = Result<(usize, Token, usize), LexerError>> + '_> {
        Box::new(self)
    }

    fn reset(&mut self) {
        // Reset the inner lexer
        self.inner = Token::lexer(self.source);
    }

    fn token_count(&self) -> Option<usize> {
        None // Not easily determinable without consuming all tokens
    }
}

/*
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_basic_tokens() {
        let input = "program Test; begin end.";
        let mut lexer = Lexer::new(input);

        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::Program, _)))));
        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::Identifier(_), _)))));
        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::Semicolon, _)))));
        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::Begin, _)))));
        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::End, _)))));
        assert!(matches!(lexer.next_token(), Some(Ok((_, Token::Dot, _)))));
        assert!(matches!(lexer.next_token(), None));
    }

    #[test]
    fn test_peek() {
        let input = "x := 42";
        let mut lexer = Lexer::new(input);

        // First peek should return the first token
        let first_peek = lexer.peek_token();
        assert!(matches!(first_peek, Some(Ok((_, Token::Identifier(_), _))));

        // Second peek should return the same token
        let second_peek = lexer.peek_token();
        assert_eq!(
            first_peek.as_ref().map(|r| r.as_ref().map(|(_, t, _)| t)),
            second_peek.as_ref().map(|r| r.as_ref().map(|(_, t, _)| t))
        );

        // Consume the token
        let consumed = lexer.next_token();
        assert_eq!(
            first_peek.as_ref().map(|r| r.as_ref().map(|(_, t, _)| t)),
            consumed.as_ref().map(|r| r.as_ref().map(|(_, t, _)| t))
        );
    }
}
*/

#[cfg(test)]
mod paren_star_comment_tests {
    use super::*;

    fn collect_tokens(source: &str) -> Vec<Token> {
        let mut lexer = Lexer::new(source);
        let mut tokens = Vec::new();
        while let Some(Ok((_, tok, _))) = lexer.next_token() {
            tokens.push(tok);
        }
        tokens
    }

    #[test]
    fn test_paren_star_comment_skipped() {
        let tokens = collect_tokens("begin (* a (b) * c *) end");
        assert_eq!(tokens, vec![Token::Begin, Token::End]);
    }

    #[test]
    fn test_paren_star_comment_banner_before_code() {
        // A comment banner before the first token must not break parsing.
        let tokens = collect_tokens("(* banner *) program P;");
        assert_eq!(
            tokens,
            vec![
                Token::Program,
                Token::Identifier("P".into()),
                Token::Semicolon
            ]
        );
    }

    #[test]
    fn test_unterminated_paren_star_comment_yields_no_tokens() {
        // An unterminated `(*` runs to EOF; nothing but prior tokens survives.
        let tokens = collect_tokens("begin (* never closed");
        assert_eq!(tokens, vec![Token::Begin]);
    }

    #[test]
    fn test_all_three_comment_forms_skipped() {
        let tokens = collect_tokens("// line\n{ brace } (* paren-star *) x");
        assert_eq!(tokens, vec![Token::Identifier("x".into())]);
    }
}
