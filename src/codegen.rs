use self::code_generator::Codegen;
use crate::{
    utils::{Error, Result, ErrorKind},
    parser::SyntaxTree, lexer::Position,
};
use cranelift_codegen::verifier::VerifierErrors;
use cranelift_module::ModuleError;
use std::{fs::File, io::Write};
use std::path::Path;

mod code_generator;
mod fn_gen;
mod gen_type;
mod comp_kind;
pub(crate) mod print_bridge;

pub fn build(syntax_tree: SyntaxTree) -> Result<()> {
    let (mem, bridge) = compile(syntax_tree)?;
    let print_library = if cfg!(target_env = "msvc") { "main_print.lib" } else { "libmain_print.a" };
    print_bridge::compile(&bridge, Path::new(print_library))?;

    File::create("main.o")
        .and_then(|mut file| file.write_all(&mem))
        .map_err(|err|Error::new(ErrorKind::Codegen, err.to_string(), Position::zero()))?;
    Ok(())
}

pub(crate) fn compile(syntax_tree: SyntaxTree) -> Result<(Vec<u8>, String)> {
    let (object, bridge) = Codegen::new()?.compile(syntax_tree)?;
    let bytes = object.emit()
        .map_err(|err|Error::new(ErrorKind::Codegen, err.to_string(), Position::zero()))?;
    Ok((bytes, bridge))
}

impl From<ModuleError> for Error {
    fn from(err: ModuleError) -> Error {
        Error::new(ErrorKind::Codegen, err.to_string(), Position::zero())
    }
}

impl From<VerifierErrors> for Error {
    fn from(err: VerifierErrors) -> Error {
        Error::new(ErrorKind::Codegen, err.to_string(), Position::zero())
    }
}

impl From<&str> for Error {
    fn from(err: &str) -> Error {
        Error::new(ErrorKind::Codegen, err.to_string(), Position::zero())
    }
}

#[cfg(test)]
mod tests {
    use crate::{parser, type_check, utils::Result};
    use super::code_generator::Codegen;

    #[test]
    fn compile_expression_types() -> Result<()> {
        let source = r#"
            struct Data { arr: [int; 2], }
            enum Option { None, Some, }
            fn main() {
                let arr = [[1, 2], [3, 4]];
                let i = 0;
                mut .arr[i][1] = 5;
                let item = .arr[i][1];
                let cmp = 2 < 3;
                let eq = [1, 2] == [1, 3];
                let group = { 1 + 2 };
                let branch = if cmp { 1 } else { 2 };
                let data = .Data{arr: [1, 2]};
                let field = .data.arr[0];
                let option = .Option::Some;
                match option {
                    case Option::Some { let x = 1; }
                    case Option::None { let x = 2; }
                }
            }
        "#;
        let mut tree = parser::parse(source)?;
        type_check::type_check(&mut tree)?;
        Codegen::new()?.compile(tree)?;
        Ok(())
    }

    #[test]
    fn compile_void_main_call() -> Result<()> {
        let mut tree = parser::parse("fn main() { return; }\nfn caller() { .main(); }")?;
        type_check::type_check(&mut tree)?;
        Codegen::new()?.compile(tree)?;
        Ok(())
    }

    #[test]
    fn compile_qualified_nested_functions() -> Result<()> {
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
            fn outer() -> int {
                fn caller() -> int { .other() }
                fn other() -> int { 30 }
                .caller()
            }
            fn recursive() -> int {
                fn count(n: int) -> int {
                    if n == 0 { 0 } else { .count(n - 1) + 1 }
                }
                .count(3)
            }
            fn use_map() {
                fn helper() -> int { 5 }
                iter [1, 2] => map n: .helper() + n
                    for i { let value = 1; }
            }
            fn main() {
                let a = .first();
                let b = .second();
                let c = .outer();
                let d = .helper();
                let e = {
                    fn helper() -> int { 40 }
                    .helper()
                };
                let g = {
                    fn helper() -> int { 50 }
                    .helper()
                };
                let f = .recursive();
                .use_map();
            }
        "#;
        let mut tree = parser::parse(source)?;
        type_check::type_check(&mut tree)?;
        Codegen::new()?.compile(tree)?;
        Ok(())
    }

}
