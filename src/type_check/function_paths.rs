use std::collections::HashMap;

use crate::{
    parser::{Expression, ExpressionKind, Fn, Path, PathElement, Signature, SyntaxTree},
    utils::{Result, ThrowablePosition},
};

pub(super) fn qualify(tree: &mut SyntaxTree) -> Result<Vec<Signature>> {
    let mut resolver = FunctionPaths {
        scopes: Vec::new(),
        nested_functions: Vec::new(),
        next_block: 0,
    };
    for fun in tree.fns_impls_mut() {
        resolver.function(fun)?;
    }
    Ok(resolver.nested_functions)
}

struct FunctionPaths {
    scopes: Vec<HashMap<String, Path>>,
    nested_functions: Vec<Signature>,
    next_block: usize,
}

impl FunctionPaths {
    fn function(&mut self, fun: &mut Fn) -> Result<()> {
        // '$' is not a source identifier character, so these namespaces cannot collide with user names.
        let parent = child_path(fun.signature().path(), "$nested");
        self.block(fun.body_mut(), &parent)
    }

    fn block(&mut self, expressions: &mut [Expression], parent: &Path) -> Result<()> {
        let mut scope = HashMap::new();
        for expr in expressions.iter_mut() {
            let fun = match &mut expr.kind {
                ExpressionKind::Fn(fun) => Some(fun),
                ExpressionKind::Return(value) => match &mut value.kind {
                    ExpressionKind::Fn(fun) => Some(fun),
                    _ => None,
                },
                _ => None,
            };
            if let Some(fun) = fun {
                let Some(PathElement::Name(name)) = fun.signature().path().elements().first() else {
                    return expr.span.syntax("Expected a nested function name".into());
                };
                let name = name.clone();
                let path = child_path(parent, &name);
                if scope.insert(name.clone(), path.clone()).is_some() {
                    return expr.span.syntax(format!("Function already defined in this scope: {}", name));
                }
                *fun.signature_mut().path_mut() = path;
                self.nested_functions.push(fun.signature().clone());
            }
        }

        self.scopes.push(scope);
        for expr in expressions {
            self.expression(expr, parent)?;
        }
        self.scopes.pop();
        Ok(())
    }

    fn child_block(&mut self, expressions: &mut [Expression], parent: &Path) -> Result<()> {
        let name = format!("$block{}", self.next_block);
        self.next_block += 1;
        self.block(expressions, &child_path(parent, &name))
    }

    fn expression(&mut self, expr: &mut Expression, parent: &Path) -> Result<()> {
        match &mut expr.kind {
            ExpressionKind::Fn(fun) => {
                if !fun.signature().path().elements().iter().any(|element| matches!(element, PathElement::Name(name) if name == "$nested")) {
                    return expr.span.syntax("Function declarations must appear in a block".into());
                }
                self.function(fun)?;
            }
            ExpressionKind::Call(signature, params) => {
                if signature.self_ty().is_none() {
                    let elements = signature.path().elements();
                    if let Some(PathElement::Name(name)) = elements.first()
                        && (elements.len() == 1 || elements.iter().any(|element| matches!(element, PathElement::Name(name) if name == "$nested")))
                    {
                        // Names not found locally are resolved against global functions by the type checker.
                        let path = self.scopes.iter().rev().find_map(|scope| scope.get(name))
                            .cloned()
                            .unwrap_or_else(|| Path::from(name));
                        *signature.path_mut() = path;
                    }
                }
                for param in params {
                    self.expression(param, parent)?;
                }
            }
            ExpressionKind::New(_, values)
            | ExpressionKind::Array(values)
            | ExpressionKind::Print(values, _) => {
                for value in values {
                    self.expression(value, parent)?;
                }
            }
            ExpressionKind::Field(value, _, _)
            | ExpressionKind::Let(_, value)
            | ExpressionKind::UnOp(_, value)
            | ExpressionKind::Return(value) => self.expression(value, parent)?,
            ExpressionKind::Mut(left, right)
            | ExpressionKind::BinOp(_, left, right)
            | ExpressionKind::Index(left, right, _) => {
                self.expression(left, parent)?;
                self.expression(right, parent)?;
            }
            ExpressionKind::If(condition, if_body, else_body) => {
                self.expression(condition, parent)?;
                self.child_block(if_body, parent)?;
                if let Some(else_body) = else_body {
                    self.child_block(else_body, parent)?;
                }
            }
            ExpressionKind::While(condition, body) => {
                self.expression(condition, parent)?;
                self.child_block(body, parent)?;
            }
            ExpressionKind::Fold(iter, _, accumulator, body) => {
                self.expression(iter, parent)?;
                if let Some((initial, _)) = accumulator {
                    self.expression(initial, parent)?;
                }
                self.child_block(body, parent)?;
            }
            ExpressionKind::Iter(input, transforms, _) => {
                self.expression(input, parent)?;
                for transform in transforms {
                    let Some(PathElement::Name(name)) = transform.fun.signature().path().elements().first() else {
                        return transform.span.syntax("Expected an iterator function name".into());
                    };
                    let mut path = Path::from(name);
                    let scope = format!("$transform{}", self.next_block);
                    self.next_block += 1;
                    path.extend(child_path(parent, &scope));
                    *transform.fun.signature_mut().path_mut() = path;
                    self.function(&mut transform.fun)?;
                }
            }
            ExpressionKind::Group(body) | ExpressionKind::Case(_, body) => {
                self.child_block(body, parent)?;
            }
            ExpressionKind::Match(value, cases) => {
                self.expression(value, parent)?;
                for (_, body) in cases.iter_mut() {
                    self.child_block(body, parent)?;
                }
            }
            ExpressionKind::Impl(_, functions, _) => {
                for fun in functions {
                    self.function(fun)?;
                }
            }
            ExpressionKind::Signature(_)
            | ExpressionKind::Data(_)
            | ExpressionKind::Trait(_)
            | ExpressionKind::Range(_, _)
            | ExpressionKind::Literal(_)
            | ExpressionKind::Void
            | ExpressionKind::Symbol(_)
            | ExpressionKind::Path(_) => {}
        }
        Ok(())
    }
}

fn child_path(parent: &Path, name: &str) -> Path {
    let mut path = Path::from(name);
    path.extend(parent.clone());
    path
}
