use itertools::Itertools;

use crate::{
    lexer::{Delimeter, Span, Token, TokenKind}, parser::{Expression, ExpressionKind, Fn, Parser, Type, Signature}, utils::{Result, ThrowablePosition}
};

use super::BlockDefinition;

#[derive(Default)]
pub struct FnDef;

impl BlockDefinition for FnDef {
    fn id(&self) -> &str {
        "fn"
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        let mut tokens = header.into_iter();

        let name = match tokens.next().map(|t|t.kind.clone()) {
            Some(TokenKind::Ident { name: value, forced_tag: false }) => value,
            _ => {
                return span.syntax("Expected an identifier as function name".into())
            }
        };

        let (param_names, param_types) : (Vec<String>, Vec<Type>) = match tokens.next().map(|t|t.kind.clone()) {
            Some(TokenKind::Group(Delimeter::Parens, params)) => {
                parser.iter_parameter(params.clone())
                    .map(|parameter| parameter.and_then(|(name, mut tokens)| -> Result<_> {
                        if name == "self" && tokens.is_empty() {
                            Ok((name, Type::Inferred))
                        } else {
                            assert!(tokens.len() == 1);
                            Ok((name, Type::from(tokens.remove(0))?))
                        }
                    }))
                    .process_results(|iter| iter.unzip())?
            }
            _ => return span.syntax("Expected parameters in parens".into()),
        };

        let returns = match (tokens.next().map(|t|t.kind.clone()), tokens.next()) {
            (None, None) => Type::Void,
            (Some(TokenKind::Arrow), Some(token)) => Type::from(token)?,
            _ => return span.syntax("Unexpected symbols after function header".into()),
        };

        let ty = if param_names.len() > 0 && param_names[0] == "self" {
            Some(Type::Inferred)
        } else {
            None
        };
        let signature = Signature::new(ty, name.into(), param_types, returns);

        if body.is_empty() {
            Ok(ExpressionKind::Signature(signature))
        } else {
            let mut body: Vec<_> = parser.iter_statement(body)
                                    .map_ok(Expression::return_if_forward)
                                    .try_collect()?;
            if let Some(Expression { kind, span, .. }) = body.last() && !matches!(kind, ExpressionKind::Return(_)) {
                body.push(Expression::new(ExpressionKind::Return(Box::new(Expression::new(ExpressionKind::Void, span.clone()))), span.clone()));
            }
            let fun = Fn::new(signature, param_names, body);
            Ok(ExpressionKind::Fn(fun))
        }
    }
    
    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}


#[derive(Default)]
pub struct Impl;

impl BlockDefinition for Impl {
    fn id(&self) -> &str {
        "impl"
    }

    fn parse(&self, span: &Span, header: Vec<Token>, body: Vec<Token>, parser: &Parser) -> Result<ExpressionKind> {
        let header = header.iter().map(|t|&t.kind).collect_vec();
        let (type_name, trait_name) = match header.as_slice() {
            [TokenKind::Ident { name, forced_tag: false }] => (name.clone(), None),
            [TokenKind::Ident { name: trait_name, forced_tag: false }, TokenKind::Ident { name: for_, forced_tag: false }, TokenKind::Ident { name, forced_tag: false }]
                if for_ == "for" => (name.clone(), Some(trait_name.clone())),
            _ => return span.syntax("Expected symbol as type name or trait".into()),
        };

        let fns = parser.iter_block(body)
            .map(|exp| exp.and_then(|exp| {
                if let ExpressionKind::Fn(mut fun) = exp.kind.clone() {
                    fun.set_self_type(&type_name);
                    Ok(fun) 
                }
                else { return span.syntax("Expected symbol as type name".into()); }
            }))
            .try_collect()?;
        Ok(ExpressionKind::Impl(type_name.to_owned(), fns, trait_name))
    }
    
    fn parse_chained(&self, span: &Span, _: Vec<Token>, _: Vec<Token>, _: Expression, _: &Parser) -> Result<ExpressionKind> {
        span.syntax("Unexpected input, block doesn't handle input".into())
    }
}
