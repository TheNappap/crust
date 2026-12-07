
use std::{collections::{hash_map::Entry, HashMap}};

use itertools::Itertools;

use crate::{lexer::{Literal, Position, Span}, parser::{BinOpKind, Expression, ExpressionKind, Fn, Path, Signature, SyntaxTree, Type}, utils::{Error, ErrorKind, Result, ThrowablePosition}};

mod function_paths;


pub fn type_check(syntax_tree: &mut SyntaxTree) -> Result<()> {
    let nested_functions = function_paths::qualify(syntax_tree)?;
    let mut data_map = HashMap::new();
    let _: () = syntax_tree.data_types()
        .map(|(data, span)| match data_map.entry(Path::from(data.name())) {
            Entry::Occupied(_) => return span.type_("Data structure already defined".into()),
            Entry::Vacant(v) => { v.insert((data.to_owned(), span.to_owned())); Ok(()) },
        })
        .try_collect()?;

    let mut functions: HashMap<_,_> = syntax_tree.imports().cloned().map(|sig| (sig.path().to_owned(), sig) ).collect();
    for fun in syntax_tree.fns_impls() {
        functions.insert(fun.signature().path().to_owned(), fun.signature().clone()); 
    }
    for signature in nested_functions {
        functions.insert(signature.path().to_owned(), signature);
    }
    functions.values_mut().try_for_each(|sig| sig.params_mut().try_for_each(|ty| data_map.check_named_type(ty)))?;

    let mut type_checker = TypeCheck::new(&functions, &data_map);
    for fun in syntax_tree.fns_impls_mut() {
        type_checker.check_fun(fun)?
    }
    syntax_tree.add_hidden_fns(type_checker.hidden_fns());
    Ok(())
}

trait DataTypeCheck {
    fn check_type_name(&self, name: &str) -> Result<Type>;

    fn check_named_type(&self, ty: &mut Type) -> Result<()> {
        if let Type::Named(name) = ty {
            *ty = self.check_type_name(name)?.to_owned();
        };
        Ok(())
    } 
}

impl DataTypeCheck for HashMap<Path, (Type, Span)> {
    fn check_type_name(&self, name: &str) -> Result<Type> {
        let path = name.into();
        match self.get(&path) {
            Some((data, _)) => Ok(data.to_owned()),
            None => return Err(Error::new(ErrorKind::Type, format!("Data structure not found: {}", name), Position::zero()))
        }
    }
}

struct TypeCheck<'f> {
    variables: HashMap<String, Type>,
    functions: &'f HashMap<Path, Signature>,
    data_types: &'f HashMap<Path, (Type, Span)>,
    hidden_fns: Vec<Fn>,
}

impl<'f> TypeCheck<'f> {
    fn new(functions: &'f HashMap<Path, Signature>, data_types: &'f HashMap<Path, (Type, Span)>) -> TypeCheck<'f> {
        TypeCheck {
            variables: HashMap::new(),
            functions,
            data_types,
            hidden_fns: vec![],
        }
    }

    fn hidden_fns(self) -> Vec<Fn> {
        self.hidden_fns
    }

    fn check_fun(&mut self, fun: &mut Fn) -> Result<()> {
        if let Some(ty) = fun.signature_mut().self_ty_mut() {
            self.data_types.check_named_type(ty)?;
        }
        for (name, ty) in fun.params_mut() {
            self.data_types.check_named_type(ty)?;
            self.variables.insert(name.clone(), ty.clone());
        }
        self.data_types.check_named_type(fun.signature_mut().returns_mut())?;
        for expr in fun.body_mut() {
            self.check_expression(expr)?;
        }
        if *fun.signature().returns() == Type::Inferred {
            let return_type = fun.body().fold(Type::Void, |acc, expr| {
                match &expr.kind {
                    ExpressionKind::Return(expr) => expr.ty.clone(),
                    _ => acc,
                }
            });
            *fun.signature_mut().returns_mut() = return_type;
        }
        Ok(())
    }

    fn check_group(&mut self, exprs: &mut Vec<Expression>) -> Result<Type> {
        let size = exprs.len();
        for expr in exprs.iter_mut().take(size) {
            self.check_expression(expr)?;
        }
        match exprs.last() {
            Some(expr) if expr.forward => Ok(expr.ty.clone()),
            _ => Ok(Type::Void),
        }
    }

    fn check_expression(&mut self, expr: &mut Expression) -> Result<Type> {
        let span = expr.span.clone();
        let mut ty = match &mut expr.kind {
            ExpressionKind::Void => Type::Void,
            ExpressionKind::Call(signature, params) => {
                let receiver_type = if let Some(Type::Inferred) = signature.self_ty() {
                    if params.is_empty() {
                        return span.type_("Expected a receiver for method call".into());
                    }
                    let ty = self.check_expression(&mut params[0])?;
                    signature.set_self_type(&ty.name());
                    Some(ty)
                } else {
                    None
                };
                let Some(found) = self.functions.get(signature.path()) else {
                    return span.type_(format!("No function found with this name: {}", signature.path()));
                };
                *signature = found.clone();

                if params.len() != signature.params().len() {
                    return span.type_(format!("Expected {} parameters, got {}", signature.params().len(), params.len()));
                }
                params.iter_mut()
                      .enumerate()
                      .map(|(i, expr)| match &receiver_type {
                            Some(ty) if i == 0 => Ok(ty.clone()),
                            _ => self.check_expression(expr),
                      })
                      .zip(signature.params())
                      .map(|(r,t)| {
                            r.and_then(|ty| {
                                if *t != ty {
                                    return span.type_(format!("Mismatched types for parameter, expected: {}, got: {}", t.name(), ty.name()).into());
                                }
                                Ok(ty)
                            })
                      })
                      .try_for_each(|x| x.map(|_| ()))?;

                self.data_types.check_named_type(signature.returns_mut())?;
                signature.returns().clone()
            },
            ExpressionKind::Return(expr) => {
                self.check_expression(expr)?;
                Type::Never
            },
            ExpressionKind::Fn(fun) => {
                self.check_fun(fun)?;
                self.hidden_fns.push(fun.clone());
                Type::Void
            }
            ExpressionKind::Impl(name, fns, _) => {
                self.data_types.check_type_name(name)?;
                fns.iter_mut().try_for_each(|fun| self.check_fun(fun))?;
                Type::Void
            }
            ExpressionKind::Data(_) => {
                Type::Void
            }
            ExpressionKind::New(name, exprs) => {
                let mut ty = self.data_types.check_type_name(name)?;
                let variant_type = ty.clone();

                match &mut ty {
                    Type::Struct(_, fields) => {
                        let field_count = fields.values().count();
                        if field_count != exprs.len() {
                            return span.type_(format!("Expected {} fields, got {}", field_count, exprs.len()));
                        }
                        let offsets: Vec<i32> = fields.iter().zip(exprs.into_iter())
                            .map(|((_,(ty, offset)), expr)| -> Result<_> { 
                                let expr_ty =  self.check_expression(expr)?;
                                if *ty != expr_ty {
                                    return expr.span.type_("Mismatch types for parameter expression".into());
                                }
                                Ok(*offset)
                            })
                            .try_collect()?;
                        for (i, (_, (_, offset))) in  fields.iter_mut().enumerate() {
                            if i == 0 { *offset = 0; }
                            else { *offset = offsets[i] }
                        }
                    }
                    Type::Enum(_, variants) => {
                        assert!(exprs.len() == 1);
                        let ExpressionKind::Data(data) = &exprs[0].kind else {
                            return expr.span.type_("Enum variant parsing failed".into());
                        };
                        let Some(_) = variants.get(&data.name()) else {
                            return expr.span.type_("Enum variant not found".into());
                        };
                        exprs[0].ty = variant_type;
                    }
                    _ => return expr.span.type_("The type of data structure is not well defined".into())
                }
                    
                ty
            }
            ExpressionKind::Field(expr, field_name, field_offset) => {
                let ty = self.check_expression(expr)?;

                match ty {
                    Type::Struct(_, map) => {
                        let Some((ty, offset)) = map.get(field_name) else {
                            return expr.span.type_(format!("No field found with this name: {}", field_name));
                        };

                        *field_offset = *offset;
                        ty.to_owned()
                    },
                    _ => return expr.span.type_(format!("No field for type: {}", ty.name()))
                }
            }
            ExpressionKind::Let(symbol, expr) => {
                let ty = self.check_expression(expr)?;
                if symbol.ty != Type::Inferred && symbol.ty != ty {
                    return expr.span.type_(format!("Mismatch types for assignment, expected: {}", symbol.ty.name()));
                }
                self.variables.insert(symbol.name.clone(), ty.clone());
                symbol.ty = ty.clone();
                ty
            },
            ExpressionKind::Mut(target, value) => {
                let mut root = &**target;
                while let ExpressionKind::Field(parent, _, _) | ExpressionKind::Index(parent, _, _) = &root.kind {
                    root = parent;
                }
                if let ExpressionKind::Symbol(name) = &root.kind && !self.variables.contains_key(name) {
                    return root.span.type_(format!("No variable found with this name: {}", name));
                }
                let target_ty = self.check_expression(target)?;
                let value_ty = self.check_expression(value)?;
                if target_ty != value_ty {
                    return value.span.type_(format!("Mismatch types for assignment, expected: {}, but got {}", target_ty.name(), value_ty.name()));
                }
                value_ty
            },
            ExpressionKind::If(condition, if_body, else_body) => {
                let cond_ty = self.check_expression(condition)?;
                if cond_ty != Type::Bool {
                    return expr.span.type_("Expected a boolean type as condition".into());
                }
                let if_type = self.check_group(if_body)?;
                if let Some(else_body) = else_body {
                    let else_type = self.check_group(else_body)?;
                    if if_type != else_type {
                        return expr.span.type_("Type of if block and else block should be the same".into());
                    }
                    if_type
                } else {
                    Type::Void
                }
            },
            ExpressionKind::While(condition, while_body) => {
                let ty = self.check_expression(condition)?;
                if ty != Type::Bool {
                    return expr.span.type_("Expected a boolean type as condition".into());
                }
                for expr in while_body {
                    self.check_expression(expr)?;
                }
                Type::Void
            },
            ExpressionKind::Fold(iter, var_symbol, accumulator, for_body) => {
                if let Some(acc) = accumulator.as_mut() {
                    let ty = self.check_expression(&mut acc.0)?;
                    assert!(acc.1.ty == Type::Inferred);
                    acc.1.ty = ty;
                    self.variables.insert(acc.1.name.clone(), acc.1.ty.clone());
                }

                let ty = self.check_expression(iter)?;
                if let Type::Iter(iter_ty) = ty {
                    if let Type::Array(arr_type, _) = *iter_ty {
                        if var_symbol.ty == Type::Inferred {
                            var_symbol.ty = *arr_type.clone();
                        }
                        self.variables.insert(var_symbol.name.clone(), var_symbol.ty.clone());
                        if *arr_type != var_symbol.ty {
                            return expr.span.type_("Array type and for type do not match".into());
                        }
                        for expr in for_body {
                            self.check_expression(expr)?;
                        }
                    } else if let Type::Range(_) = *iter_ty {
                        if var_symbol.ty == Type::Inferred {
                            var_symbol.ty = Type::Int;
                        }
                        self.variables.insert(var_symbol.name.clone(), var_symbol.ty.clone());
                        if Type::Int != var_symbol.ty {
                            return expr.span.type_("Range type and for type do not match".into());
                        }
                        for expr in for_body {
                            self.check_expression(expr)?;
                        }
                    } else {
                        return expr.span.type_("Expected array or range as iterator".into());
                    }
                    accumulator.as_ref().map_or(Type::Void, |(_, symbol)| symbol.ty.clone())
                } else {
                    return expr.span.type_("Expected iter as input for loop block".into());
                }
            },
            ExpressionKind::Iter(input_expr, iter_transforms, len) => {
                let ty = self.check_expression(input_expr)?;
                let (iter_len, el_ty) = match &ty {
                    Type::Array(arr_ty, l) => (*l as u32, *arr_ty.clone()),
                    Type::Range(l) => (*l as u32, Type::Int),
                    _ => return expr.span.type_("Expected array or range as iter input".into()),
                };
                *len = iter_len;

                let mut in_type = el_ty;
                for transform in iter_transforms {
                    transform.fun.signature_mut().params_mut().for_each(|param_type| {
                        if *param_type == Type::Inferred {
                            *param_type = in_type.clone();
                        }
                    });

                    self.check_fun(&mut transform.fun)?;
                    self.hidden_fns.push(transform.fun.clone());
                    in_type = transform.fun.signature().returns().clone();
                }
                Type::Iter(Box::new(ty))
            },
            ExpressionKind::Range(start, end) => Type::Range((*end-*start) as u32),
            ExpressionKind::Group(body) => self.check_group(body)?,
            ExpressionKind::Literal(Literal::Int(_)) => Type::Int,
            ExpressionKind::Literal(Literal::Float(_)) => Type::Float,
            ExpressionKind::Literal(Literal::Bool(_)) => Type::Bool,
            ExpressionKind::Literal(Literal::String(_)) => Type::String,
            ExpressionKind::Print(exprs, _) => {
                let (format, args) = exprs.split_first_mut().expect("Print must have a format");
                if self.check_expression(format)? != Type::String {
                    return format.span.type_("Expected string as print format".into());
                }
                for expr in args {
                    self.check_expression(expr)?;
                }
                Type::Void
            },
            ExpressionKind::BinOp(kind, param1, param2) => {
                let ty = self.check_expression(param1)?;
                if ty != self.check_expression(param2)? {
                    return expr.span.type_(format!("Mismatch types for operands, expected: {}", ty.name()));
                }

                let out_ty = match kind {
                    BinOpKind::Eq | BinOpKind::Neq | BinOpKind::Less | BinOpKind::LessEq | BinOpKind::Great | BinOpKind::GreatEq => Type::Bool,
                    _ => ty.clone()
                };

                let ordering = matches!(kind, BinOpKind::Less | BinOpKind::LessEq | BinOpKind::Great | BinOpKind::GreatEq);
                if (ordering || matches!(kind, BinOpKind::Eq | BinOpKind::Neq)) && !is_comparable(&ty, ordering) {
                    let comparison = if ordering { "ordered" } else { "compared" };
                    return span.type_(format!("Values of type {} can't be {}", ty.name(), comparison));
                }

                out_ty
            },
            ExpressionKind::UnOp(_, param) => self.check_expression(param)?,
            ExpressionKind::Symbol(name) => {
                match self.variables.get(name) {
                    Some(ty) => ty.clone(),
                    None if expr.ty != Type::Inferred => {
                        self.variables.insert(name.clone(), expr.ty.clone());
                        expr.ty.clone()
                    },
                    None => return span.type_(format!("Can't infer type for {}", name)),
                }
            },
            ExpressionKind::Array(list) => {
                let mut ty = Type::Inferred;
                for expr in list.iter_mut() {
                    let el_ty = self.check_expression(expr)?;
                    if ty == Type::Inferred {
                        ty = el_ty.clone();
                    }
                    if ty != el_ty {
                        return expr.span.type_(format!("Mismatch types for array elements, expected: {}", el_ty.name()));
                    }
                }
                Type::Array(Box::new(ty), list.len())
            },
            ExpressionKind::Index(collection, index, coll_length) => {
                if self.check_expression(index)? != Type::Int {
                    return expr.span.type_("Expected int as index".into());
                }
                match self.check_expression(collection)? {
                    Type::Array(ty, length) => {
                        if let ExpressionKind::Literal(Literal::Int(i)) = index.kind && (i < 0 || i as usize >= length) {
                            return index.span.type_(format!("Index {} is out of bounds for an array of length {}", i, length));
                        }
                        *coll_length = length as u32;
                        *ty
                    },
                    _ => return expr.span.type_("Expected array to index into".into()),
                }
            },
            ExpressionKind::Match(expr, cases) => {
                let match_type = self.check_expression(expr)?;
                let ty = cases.iter_mut()
                    .map(|(pattern, exprs)|{
                        if !pattern.matches_on(&match_type) {
                            return expr.span.type_("Unexpected pattern".into());
                        }
                        let ty = self.check_group(exprs)?;
                        Ok(ty)
                    })
                    .try_fold(None, |acc, ty| {
                        match acc {
                            None => Ok(Some(ty?)),
                            Some(acc) => {
                                if acc != ty? {
                                    return expr.span.type_("Type of case blocks do not match".into());
                                }
                                Ok(Some(acc))
                            }
                        }
                    })?.unwrap();
                ty
            },
            ExpressionKind::Path(_) => unreachable!(),
            ExpressionKind::Case(..) => unreachable!(),
            ExpressionKind::Signature(_) => unreachable!(),
            ExpressionKind::Trait(_) => unreachable!(),
        };
        self.data_types.check_named_type(&mut ty)?;
        if expr.ty != Type::Inferred && expr.ty != ty {
            return span.type_(format!("Mismatch type for expression, expected: {}, got: {}", expr.ty.name(), ty.name()));
        }
        expr.ty = ty.clone();
        Ok(ty)
    }
}

fn is_comparable(ty: &Type, ordering: bool) -> bool {
    match ty {
        Type::Int | Type::Float | Type::Bool | Type::String | Type::Enum(_, _) => true,
        Type::Array(element, _) => !ordering && is_comparable(element, false),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::type_check;
    use crate::{parser::{parse, ExpressionKind, Type}, utils::Result};

    fn check(body: &str) -> Result<()> {
        let source = format!("struct Data {{\n    arr: [int; 2],\n}}\nfn main() {{\n{}\n}}\n", body);
        type_check(&mut parse(&source)?)
    }

    #[test]
    fn mut_array_elements() -> Result<()> {
        check("let arr = [[1, 2], [3, 4]];\nlet i = 1;\nmut .arr[i][0] = 5;\nmut .arr[0] = [6, 7];")?;
        check("let data = .Data{arr: [1, 2]};\nmut .data.arr[1] = 3;")
    }

    #[test]
    fn mut_array_element_type_mismatch() {
        assert!(check("let arr = [1, 2];\nmut .arr[0] = 1.5;").is_err());
        assert!(check("let arr = [[1, 2]];\nmut .arr[0] = 3;").is_err());
        assert!(check("let arr = [1, 2];\nmut .arr[true!] = 3;").is_err());
    }

    #[test]
    fn mut_field_of_array_element() -> Result<()> {
        check("let ds = [.Data{arr: [1, 2]}, .Data{arr: [3, 4]}];\nmut .ds[1].arr[0] = 5;")
    }

    #[test]
    fn mut_unknown_variable() {
        let err = check("mut .nope[0] = 3;").expect_err("Should fail on an unknown variable");
        assert!(err.to_string().contains("No variable found with this name: nope"), "{}", err);
    }

    #[test]
    fn forced_tag_in_name_position() {
        for source in ["fn foo!() {\n}\n", "struct S! {\n    x: int,\n}\n", "fn f(x!: int) {\n}\n", "fn f(x: int!) {\n}\n",
                       "enum E {\n    A,\n}\nfn main() {\n    match .E::A {\n        case E::A!: println \"a\";\n    }\n}\n"] {
            assert!(parse(source).is_err(), "Should be a syntax error: {}", source);
        }
    }

    #[test]
    fn unknown_function() {
        let err = check(".nope();").expect_err("Should fail on an unknown function");
        assert!(err.to_string().contains("No function found with this name: nope"), "{}", err);
        let err = check("let x = 1;\nlet y = x.nope();").expect_err("Should fail on an unknown method");
        assert!(err.to_string().contains("No function found with this name: int::nope"), "{}", err);
    }

    #[test]
    fn comparisons() -> Result<()> {
        check("let a = true! == false!;\nlet b = false! < true!;\nlet c = \"a\" < \"b\";\nlet d = [[1, 2]] != [[1, 3]];\nlet e = [\"x\"] == [\"y\"];")
    }

    #[test]
    fn unsupported_comparisons() {
        assert!(check("let a = [1] < [2];").is_err());
        assert!(check("let d = .Data{arr: [1, 2]};\nlet a = d == d;").is_err());
        assert!(check("let d = .Data{arr: [1, 2]};\nlet a = [d] == [d];").is_err());
    }

    #[test]
    fn literal_index_out_of_bounds() {
        assert!(check("let arr = [1, 2];\nmut .arr[2] = 3;").is_err());
        assert!(check("let arr = [1, 2];\nlet x = .arr[2];").is_err());
        assert!(check("let arr = [1, 2];\nlet x = .arr[1];").is_ok());
    }

    #[test]
    fn expression_types_include_results_and_operand_types() -> Result<()> {
        let source = r#"
            fn main() {
                let arr = [1, 2];
                let item = .arr[0];
                let comparison = 1 < 2;
                let group = { 3 < 4 };
                let branch = if comparison { 1 } else { 2 };
            }
        "#;
        let mut tree = parse(source)?;
        type_check(&mut tree)?;
        let body: Vec<_> = tree.fns_impls().next().unwrap().body().collect();

        let ExpressionKind::Let(_, array) = &body[0].kind else { panic!("Expected array binding") };
        assert_eq!(array.ty, Type::Array(Box::new(Type::Int), 2));
        let ExpressionKind::Array(elements) = &array.kind else { panic!("Expected array") };
        assert!(elements.iter().all(|element| element.ty == Type::Int));

        let ExpressionKind::Let(_, index) = &body[1].kind else { panic!("Expected index binding") };
        assert_eq!(index.ty, Type::Int);
        let ExpressionKind::Index(collection, offset, _) = &index.kind else { panic!("Expected index") };
        assert_eq!(collection.ty, array.ty);
        assert_eq!(offset.ty, Type::Int);

        let ExpressionKind::Let(_, comparison) = &body[2].kind else { panic!("Expected comparison binding") };
        assert_eq!(comparison.ty, Type::Bool);
        let ExpressionKind::BinOp(_, left, right) = &comparison.kind else { panic!("Expected comparison") };
        assert_eq!(left.ty, Type::Int);
        assert_eq!(right.ty, Type::Int);

        let ExpressionKind::Let(_, group) = &body[3].kind else { panic!("Expected group binding") };
        assert_eq!(group.ty, Type::Bool);
        let ExpressionKind::Let(_, branch) = &body[4].kind else { panic!("Expected branch binding, got {:?}", body[4]) };
        assert_eq!(branch.ty, Type::Int);
        Ok(())
    }

    #[test]
    fn rejects_unchecked_extra_operands() {
        let mut tree = parse("fn f(a: int) { return; }\nfn main() { .f(1, 2); }").unwrap();
        assert!(type_check(&mut tree).is_err());
        assert!(check("let d = .Data{arr: [1, 2], extra: 3};").is_err());
        let mut tree = parse("struct Pair { a: int, b: int, }\nfn main() { let p = .Pair{a: 1}; }").unwrap();
        assert!(type_check(&mut tree).is_err());
    }

    #[test]
    fn match_result_type_is_distinct_from_scrutinee() -> Result<()> {
        let source = r#"
            enum Option { None, Some, }
            fn main() {
                let option = .Option::Some;
                let result = match option {
                    case Option::Some { 1 }
                    case Option::None { 2 }
                };
            }
        "#;
        let mut tree = parse(source)?;
        type_check(&mut tree)?;
        let body: Vec<_> = tree.fns_impls().next().unwrap().body().collect();
        let ExpressionKind::Let(_, option) = &body[0].kind else { panic!("Expected enum binding") };
        assert!(matches!(option.ty, Type::Enum(..)));
        let ExpressionKind::New(_, variant) = &option.kind else { panic!("Expected enum construction") };
        assert_eq!(variant[0].ty, option.ty);
        let ExpressionKind::Let(_, result) = &body[1].kind else { panic!("Expected match binding") };
        assert_eq!(result.ty, Type::Int);
        let ExpressionKind::Match(scrutinee, cases) = &result.kind else { panic!("Expected match") };
        assert!(matches!(scrutinee.ty, Type::Enum(..)));
        assert!(cases.values().all(|body| body.last().unwrap().ty == Type::Int));
        Ok(())
    }

    #[test]
    fn nested_functions_resolve_in_their_lexical_scopes() -> Result<()> {
        let source = r#"
            fn helper() -> int { 100 }
            fn first() -> int {
                fn helper() -> int { 10 }
                .helper()
            }
            fn second() -> int {
                fn helper() -> int { 20 }
                .helper()
            }
        "#;
        let mut tree = parse(source)?;
        type_check(&mut tree)?;
        type_check(&mut tree)?;
        let functions: Vec<_> = tree.fns_impls().collect();
        let nested_path = |fun: &crate::parser::Fn| {
            let body: Vec<_> = fun.body().collect();
            let ExpressionKind::Fn(nested) = &body[0].kind else { panic!("Expected nested function") };
            let ExpressionKind::Return(result) = &body[1].kind else { panic!("Expected return") };
            let ExpressionKind::Call(call, _) = &result.kind else { panic!("Expected call") };
            assert_eq!(call.path(), nested.signature().path());
            nested.signature().path().clone()
        };
        assert_ne!(nested_path(functions[1]), nested_path(functions[2]));
        assert_ne!(nested_path(functions[1]), *functions[0].signature().path());
        Ok(())
    }

    #[test]
    fn nested_functions_do_not_escape_their_block() {
        let source = r#"
            fn main() {
                {
                    fn local() { return; }
                    .local();
                }
                .local();
            }
        "#;
        let mut tree = parse(source).unwrap();
        let error = type_check(&mut tree).expect_err("Nested function must not escape its block");
        assert!(error.to_string().contains("No function found with this name: local"), "{}", error);
    }

    #[test]
    fn duplicate_functions_in_one_block_are_rejected() {
        let source = r#"
            fn main() {
                fn local() { return; }
                fn local() { return; }
            }
        "#;
        let mut tree = parse(source).unwrap();
        let error = type_check(&mut tree).expect_err("Duplicate nested functions must be rejected");
        assert!(error.to_string().contains("Function already defined in this scope: local"), "{}", error);
    }
}