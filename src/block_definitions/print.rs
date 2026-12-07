
use itertools::Itertools;

use crate::{
    lexer::{Literal, Span, Token}, parser::{
        BinOpKind, ExpressionKind, Parser, Signature, Type, Expression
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
        parse_print(span, header, body, parser, None)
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
        parse_print(span, header, body, parser, Some("\n".into()))
    }
    
    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}

fn parse_print(span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser, add: Option<String>) -> Result<ExpressionKind> {
    assert!(body.is_empty());
    let mut params: Vec<_> = parser.iter_expression(header).try_collect()?;
    
    let string_expr = if params.is_empty() { Expression::new(ExpressionKind::Literal(Literal::String("".into())), span.clone()) }
                                  else { params.remove(0) };
    
    let string_expr = if let Some(add_str) = add {
        let span = string_expr.span.to_owned();
        let add_token = Expression::new(ExpressionKind::Literal(Literal::String(add_str)), span.clone());
        let token = ExpressionKind::BinOp(BinOpKind::Add, Box::new(string_expr.clone()), Box::new(add_token));
        Expression::new_typed(token, span, Type::String)
    } else { string_expr.clone() };

    let args_expr = if !params.is_empty() {
        ExpressionKind::AddrOf(params)
    } else {
        ExpressionKind::Literal(Literal::Int(0))
    };

    Ok(ExpressionKind::Call(
        Signature::new(None, "__stdio_common_vfprintf".into(),vec![Type::Int,Type::Int,Type::String,Type::Int,Type::Int],Type::Void),
        vec![
            Expression::new(ExpressionKind::Literal(Literal::Int(0)), span.clone()),
            Expression::new(ExpressionKind::Call(Signature::new(None, "__acrt_iob_func".into(), vec![Type::Int], Type::Int), vec![Expression::new(ExpressionKind::Literal(Literal::Int(1)), span.clone())]), span.clone()),
            string_expr, 
            Expression::new(ExpressionKind::Literal(Literal::Int(0)), span.clone()), 
            Expression::new(args_expr, span.clone()),
        ],
    ))
}
