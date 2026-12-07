
use itertools::Itertools;

use crate::{lexer::{Delimeter, Span, Token, TokenKind}, parser::{
        Expression, ExpressionKind, Parser, Type
    }, utils::{Result, ThrowablePosition}};

use super::BlockDefinition;


#[derive(Default)]
pub struct Array;

impl BlockDefinition for Array {
    fn id(&self) -> &str {
        "array"
    }

    fn parse(&self, span: &Span, mut header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        assert!(body.is_empty());
        if header.len() != 1 {
            return span.syntax("Array parameters must be enclosed in brackets".into());
        }

        let bracket_token = header.pop().unwrap();
        if let TokenKind::Group(Delimeter::Brackets, params) = bracket_token.kind {
            let list = parser.iter_expression(params).try_collect()?;
            Ok(ExpressionKind::Array(list))
        } else {
            span.syntax("Array parameters must be enclosed in brackets".into())
        }
    }

    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}


#[derive(Default)]
pub struct Index;

impl Index {
    pub fn parse_index(&self, span: &Span, collection: Expression, mut params: Vec<Expression>) -> Result<ExpressionKind> {
        if params.len() != 1 {
            return span.syntax("Expected exactly one index".into());
        }
        let index = params.remove(0);
        Ok(ExpressionKind::Index(Box::new(collection), Box::new(index), Type::Inferred, 0))
    }
}

impl BlockDefinition for Index {
    fn id(&self) -> &str {
        "index"
    }

    fn parse(&self, span: &Span, mut header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        assert!(body.is_empty());
        assert!(!header.is_empty());

        let bracket_token = header.pop().unwrap();
        if let TokenKind::Group(Delimeter::Brackets, params) = bracket_token.kind {
            let collection = parser.parse_expression(header)?;
            let params = parser.iter_expression(params).try_collect()?;
            self.parse_index(span, collection, params)
        } else {
            return span.syntax("Expected brackets at the end of index block".into());
        }
    }

    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}

#[cfg(test)]
mod tests {
    use itertools::Itertools;

    use super::*;
    use crate::lexer::{Literal, TokenStream};

    fn parse_expression(source: &str) -> Result<ExpressionKind> {
        let tokens = TokenStream::from(source).try_collect()?;
        Ok(Parser::new().parse_expression(tokens)?.kind)
    }

    #[test]
    fn parses_bracket_array_literals() -> Result<()> {
        let ExpressionKind::Array(elements) = parse_expression("[1, 2, 3]")? else {
            panic!("Expected array expression");
        };
        assert_eq!(elements.len(), 3);
        assert!(matches!(elements[0].kind, ExpressionKind::Literal(Literal::Int(1))));
        assert!(matches!(elements[1].kind, ExpressionKind::Literal(Literal::Int(2))));
        assert!(matches!(elements[2].kind, ExpressionKind::Literal(Literal::Int(3))));
        Ok(())
    }

    #[test]
    fn named_array_requires_brackets() -> Result<()> {
        let ExpressionKind::Array(elements) = parse_expression("array [1, 2]")? else {
            panic!("Expected array expression");
        };
        assert_eq!(elements.len(), 2);
        assert!(parse_expression("array (1, 2)").is_err());
        assert!(parse_expression("array 1, 2").is_err());
        Ok(())
    }
}
