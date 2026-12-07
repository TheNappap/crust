
use itertools::Itertools;

use crate::{
    lexer::{Literal, Span, Token}, parser::{
        ExpressionKind, Parser, Expression
    }, utils::{Result, ThrowablePosition}
};

use super::BlockDefinition;


#[derive(Default)]
pub struct Print;

impl BlockDefinition for Print {
    fn id(&self) -> &str {
        "print"
    }

    fn header_can_start_with_operator(&self) -> bool {
        true
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        parse_print(span, header, body, parser, false)
    }
    
    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}


#[derive(Default)]
pub struct PrintLn;

impl BlockDefinition for PrintLn {
    fn id(&self) -> &str {
        "println"
    }

    fn header_can_start_with_operator(&self) -> bool {
        true
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        parse_print(span, header, body, parser, true)
    }
    
    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}

fn parse_print(span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser, newline: bool) -> Result<ExpressionKind> {
    assert!(body.is_empty());
    let mut params: Vec<_> = parser.iter_expression(header).try_collect()?;
    
    let string_expr = if params.is_empty() { Expression::new(ExpressionKind::Literal(Literal::String("".into())), span.clone()) }
                                  else { params.remove(0) };
    
    params.insert(0, string_expr);
    Ok(ExpressionKind::Print(params, newline))
}
