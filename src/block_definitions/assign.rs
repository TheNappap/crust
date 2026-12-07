

use itertools::Itertools;

use crate::{lexer::{Span, Token}, parser::{
        ExpressionKind, Parser, Expression, Symbol
    }, utils::{Result, ThrowablePosition}};

use super::BlockDefinition;


#[derive(Default)]
pub struct Let;

impl BlockDefinition for Let {
    fn id(&self) -> &str {
        "let"
    }

    fn parse(&self, _span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        let name_expr = parser.parse_expression(header)?;
        let symbol = match name_expr.kind {
            ExpressionKind::Symbol(name) => Symbol { name, ty: name_expr.ty },
            _ => {
                return name_expr.span.syntax("Expected an identifier as variable name".to_string());
            }
        };
        let value = parser.parse_expression(body)?;
        Ok(ExpressionKind::Let(symbol, Box::new(value)))
    }

    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}


#[derive(Default)]
pub struct Mut;

impl BlockDefinition for Mut {
    fn id(&self) -> &str {
        "mut"
    }

    fn header_can_start_with_operator(&self) -> bool {
        true
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        let mut operands: Vec<_> = parser.iter_expression(header).try_collect()?;
        if operands.len() != 1 {
            return span.syntax("Expected exactly one variable to mutate".into());
        }
        let target = operands.remove(0);
        if !is_assignable(&target) {
            return target.span.syntax(format!("Expected a variable, a field or an array element to mutate, got {:?}", target.kind));
        }
        let value = parser.parse_expression(body)?;
        Ok(ExpressionKind::Mut(Box::new(target), Box::new(value)))
    }

    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}

fn is_assignable(expr: &Expression) -> bool {
    match &expr.kind {
        ExpressionKind::Symbol(_) => true,
        ExpressionKind::Field(parent, _, _) | ExpressionKind::Index(parent, _, _) => is_assignable(parent),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use crate::{lexer::{Literal, TokenStream}, parser::{ExpressionKind, Parser}, utils::Result};
    use itertools::Itertools;

    fn parse_mut(source: &str) -> Result<ExpressionKind> {
        let tokens = TokenStream::from(source).try_collect()?;
        let statement = Parser::new().iter_statement(tokens).next().expect("Should parse a statement")?;
        Ok(statement.kind)
    }

    fn mut_target(source: &str) -> Result<ExpressionKind> {
        match parse_mut(source)? {
            ExpressionKind::Mut(target, _) => Ok(target.kind),
            kind => panic!("Expected a mut expression, got {:?}", kind),
        }
    }

    #[test]
    fn mut_array_element() -> Result<()> {
        let ExpressionKind::Index(collection, index, _) = mut_target("mut .arr[1] = 12;")? else {
            panic!("Expected an index target");
        };
        assert!(matches!(collection.kind, ExpressionKind::Symbol(ref name) if name == "arr"));
        assert!(matches!(index.kind, ExpressionKind::Literal(Literal::Int(1))));
        Ok(())
    }

    #[test]
    fn mut_nested_targets() -> Result<()> {
        let ExpressionKind::Index(collection, _, _) = mut_target("mut .arr[2][1] = 12;")? else {
            panic!("Expected an index target");
        };
        assert!(matches!(collection.kind, ExpressionKind::Index(..)));

        let ExpressionKind::Index(collection, _, _) = mut_target("mut .data.arr[1] = 4;")? else {
            panic!("Expected an index target");
        };
        assert!(matches!(collection.kind, ExpressionKind::Field(..)));
        Ok(())
    }

    #[test]
    fn mut_unassignable_target() {
        assert!(parse_mut("mut 5 = 1;").is_err());
        assert!(parse_mut("mut .f()[0] = 1;").is_err());
    }
}