use crate::{parser::{Library, Fn, Type, Signature}, lexer::{Span, Position}};

fn std_data_types() -> Vec<(Type, Span)> {
    vec![
        (Type::Struct("Range".to_owned(), [("start".to_owned(), (Type::Int, 0)),("end".to_owned(), (Type::Int, 8))].into_iter().collect()), Span::new(Position::zero(), Position::zero()))
    ]
}

fn import_functions() -> Vec<Signature> {
    vec![]
}

pub struct StdLib {
    fns: Vec<Fn>,
    imported_fns: Vec<Signature>,
    data_types: Vec<(Type, Span)>,
}

impl StdLib {
    pub fn new() -> Self {
        StdLib { fns: Vec::new(), imported_fns: import_functions(), data_types: std_data_types() }
    }
}

impl Library for StdLib {
    fn fns(&self) -> Vec<Fn> {
        self.fns.iter().cloned().collect()
    }

    fn imported_fns(&self) -> Vec<Signature> {
        self.imported_fns.iter().cloned().collect()
    }

    fn data_types(&self) -> Vec<(Type, Span)> {
        self.data_types.iter().cloned().collect()
    }
}