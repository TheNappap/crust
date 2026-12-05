

use crate::{block_definitions::{OperatorBlockDefintion, TrailingGroup, array::Index, call::Call, data::Field}, lexer::{Delimeter, Span}, parser::{Expression, ExpressionKind, OperatorKind, Path, PathElement, Type}, utils::{Result, ThrowablePosition}};

#[derive(Default)]
pub struct Dot;

impl Dot {
    fn parse_dot_no_indexing(&self, span: &Span, right: Expression, left: Option<Expression>, params: Option<Vec<Expression>>) -> Result<ExpressionKind> {
        if let Some(left) = left {
            if let Some(params) = params {
                let mut path = right;
                let mut path_inner = match path.kind {
                    ExpressionKind::Path(path) => path,
                    ExpressionKind::Symbol(symbol) => symbol.name.into(),
                    _ => return span.syntax("Expected path expression".into()),
                };
                path_inner.add(PathElement::Inferred);
                path.kind = ExpressionKind::Path(path_inner);
                Call.parse_call(span, path, params, Some(left))
            } else {
                Field.parse_field(span, left, right)
            }
        } else {
            if let Some(params) = params {
                Call.parse_call(span, right, params, None)
            } else {
                Ok(right.kind)
            }
        }
    }

    fn parse_dot(&self, span: &Span, right: Expression, left: Option<Expression>, mut trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        if let Some(TrailingGroup { delimeter: Delimeter::Braces, .. }) = trailing_groups.last() {
            let fields = trailing_groups.pop().unwrap().expressions();
            return self.parse_struct(span, right, left, fields, trailing_groups);
        }
        if trailing_groups.iter().any(|group| group.delimeter == Delimeter::Braces) {
            return span.syntax("A `{…}` group can only directly follow a struct name, as in `.Name{…}`".into());
        }

        let params = if let Some(TrailingGroup { delimeter: Delimeter::Parens, .. }) = trailing_groups.last() {
            let group = trailing_groups.pop().unwrap();
            Some(group.expressions())
        } else {
            None
        };

        let mut expression = match (&left, &params, &right.kind) {
            (None, None, ExpressionKind::Path(path)) => self.parse_enum_variant(span, path)?,
            _ => self.parse_dot_no_indexing(span, right, left, params)?,
        };

        while let Some(TrailingGroup{delimeter: Delimeter::Brackets, expressions}) = trailing_groups.pop() {
            let collection = Expression::new(expression, span.clone());
            expression = Index.parse_index(span, collection, expressions)?;
        }

        Ok(expression)
    }

    fn parse_struct(&self, span: &Span, name: Expression, left: Option<Expression>, fields: Vec<Expression>, trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        let (None, true, ExpressionKind::Symbol(symbol)) = (left, trailing_groups.is_empty(), name.kind) else {
            return span.syntax("A struct is constructed as `.Name{field: value, …}`".into());
        };
        Ok(ExpressionKind::New(Type::Named(symbol.name), fields))
    }

    fn parse_enum_variant(&self, span: &Span, path: &Path) -> Result<ExpressionKind> {
        let [PathElement::Name(variant), PathElement::Name(enum_name)] = &path.elements()[..] else {
            return span.syntax("An enum variant is written as `.Enum::Variant`".into());
        };
        let variant = Expression::new(ExpressionKind::Data(Type::Named(variant.clone())), span.clone());
        Ok(ExpressionKind::New(Type::Named(enum_name.clone()), vec![variant]))
    }
}

impl OperatorBlockDefintion for Dot {
    fn operator(&self) -> OperatorKind {
        OperatorKind::Dot
    }

    fn allow_trailing_groups(&self) -> bool {
        true
    }

    fn parse_unary_operator(&self, span: &Span, right: Expression, trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        self.parse_dot(span, right, None, trailing_groups)
    }
    
    fn parse_binary_operator(&self, span: &Span, left: Expression, right: Expression, trailing_groups: Vec<TrailingGroup>) -> Result<ExpressionKind> {
        self.parse_dot(span, right, Some(left), trailing_groups)
    }
}

#[cfg(test)]
mod tests {
    use itertools::Itertools;
    use crate::{lexer::{Literal, TokenStream}, parser::{ExpressionKind, Parser, Type}, utils::Result};

    fn parse(source: &str) -> Result<ExpressionKind> {
        let tokens = TokenStream::from(source).try_collect()?;
        Ok(Parser::new().parse_expression(tokens)?.kind)
    }

    #[test]
    fn construct_struct() -> Result<()> {
        let ExpressionKind::New(Type::Named(name), fields) = parse(".Data{a: 1, b: 2}")? else {
            panic!("Expected a struct construction");
        };
        assert_eq!(name, "Data");
        assert!(matches!(fields[..], [
            crate::parser::Expression { kind: ExpressionKind::Literal(Literal::Int(1)), .. },
            crate::parser::Expression { kind: ExpressionKind::Literal(Literal::Int(2)), .. },
        ]));
        Ok(())
    }

    #[test]
    fn construct_struct_then_field() -> Result<()> {
        let ExpressionKind::Field(data, field, _) = parse(".Data{a: 1}.a")? else {
            panic!("Expected a field access");
        };
        assert!(matches!(data.kind, ExpressionKind::New(..)));
        assert_eq!(field.name, "a");
        Ok(())
    }

    #[test]
    fn construct_enum_variant() -> Result<()> {
        let ExpressionKind::New(Type::Named(name), variant) = parse(".Option::Some")? else {
            panic!("Expected an enum construction");
        };
        assert_eq!(name, "Option");
        assert!(matches!(&variant[0].kind, ExpressionKind::Data(Type::Named(variant)) if variant == "Some"));
        Ok(())
    }

    #[test]
    fn construct_errors() {
        assert!(parse("x.Data{a: 1}").is_err());
        assert!(parse(".f(){a: 1}").is_err());
        assert!(parse("1 + {a: 1}").is_err());
        assert!(parse(".x: 1").is_err());
    }

    #[test]
    fn construct_as_statement() -> Result<()> {
        let tokens = TokenStream::from(".Data{a: 1};").try_collect()?;
        let statement = Parser::new().iter_statement(tokens).next().expect("Should parse a statement")?;
        assert!(matches!(statement.kind, ExpressionKind::New(..)));
        Ok(())
    }
}