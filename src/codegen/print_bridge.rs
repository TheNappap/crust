use std::{io::Write, path::Path, process::{Command, Stdio}};

use crate::{lexer::Position, parser::Type, utils::{Error, ErrorKind, Result}};

#[derive(Default)]
pub struct PrintBridge {
    wrappers: Vec<String>,
}

impl PrintBridge {
    pub fn add(&mut self, types: &[Type], newline: bool) -> String {
        let index = self.wrappers.len();
        let name = format!("__crust$print${index}");
        let mut args = Vec::new();
        for ty in types {
            flatten_type(ty, &mut args);
        }
        let params = args.iter().enumerate()
            .map(|(i, ty)| format!("arg{i}: {}", ty.rust_type()))
            .collect::<Vec<_>>().join(", ");
        let conversions = args.iter().enumerate()
            .filter_map(|(i, ty)| match ty {
                PrintArg::Bool => Some(format!("let arg{i} = arg{i} != 0;")),
                PrintArg::String => Some(format!("let arg{i} = unsafe {{ read_string(arg{i}) }};")),
                PrintArg::Pointer => Some(format!("let arg{i} = arg{i} as usize;")),
                _ => None,
            }).collect::<Vec<_>>().join("\n");
        let values = args.iter().enumerate()
            .map(|(i, _)| format!("&arg{i} as &dyn std::fmt::Display"))
            .collect::<Vec<_>>().join(", ");
        let separator = if args.is_empty() { "" } else { ", " };
        self.wrappers.push(format!(
            "#[unsafe(export_name = \"{name}\")]\n\
             pub unsafe extern \"C\" fn wrapper_{index}(format: *const core::ffi::c_char{separator}{params}) {{\n\
                 {conversions}\n\
                 let format = unsafe {{ read_string(format) }};\n\
                 print_format(format, &[{values}], {newline});\n\
             }}\n"
        ));
        name
    }

    pub fn source(&self) -> String {
        format!("{}\n{}", include_str!("print_runtime.rs"), self.wrappers.join("\n"))
    }
}

enum PrintArg {
    Int,
    Float,
    Bool,
    String,
    Pointer,
}

impl PrintArg {
    fn rust_type(&self) -> &'static str {
        match self {
            Self::Int => "i64",
            Self::Float => "f64",
            Self::Bool => "u8",
            Self::String => "*const core::ffi::c_char",
            Self::Pointer => "*const core::ffi::c_void",
        }
    }
}

fn flatten_type(ty: &Type, args: &mut Vec<PrintArg>) {
    match ty {
        Type::Int | Type::Enum(_, _) => args.push(PrintArg::Int),
        Type::Float => args.push(PrintArg::Float),
        Type::Bool => args.push(PrintArg::Bool),
        Type::String => args.push(PrintArg::String),
        Type::Iter(_) => args.push(PrintArg::Pointer),
        Type::Array(element, len) => {
            for _ in 0..*len {
                flatten_type(element, args);
            }
        }
        Type::Range(_) => {
            args.push(PrintArg::Int);
            args.push(PrintArg::Int);
        }
        Type::Struct(_, fields) => {
            for (ty, _) in fields.values() {
                flatten_type(ty, args);
            }
        }
        Type::Void => {}
        Type::Never | Type::Inferred | Type::Named(_) => unreachable!(),
    }
}

pub fn compile(source: &str, output: &Path) -> Result<()> {
    let error = |message: String| Error::new(ErrorKind::Codegen, message, Position::zero());
    let mut child = Command::new("rustc")
        .args(["--edition=2024", "--crate-type=staticlib", "--crate-name=crust_print", "-C", "panic=abort", "-o"])
        .arg(output)
        .arg("-")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|err| error(format!("Failed to start rustc for print bridge: {err}")))?;
    child.stdin.take().expect("piped stdin").write_all(source.as_bytes())
        .map_err(|err| error(format!("Failed to write print bridge to rustc: {err}")))?;
    let result = child.wait_with_output()
        .map_err(|err| error(format!("Failed to wait for print bridge compilation: {err}")))?;
    if !result.status.success() {
        return Err(error(format!("Failed to compile print bridge:\n{}", String::from_utf8_lossy(&result.stderr))));
    }
    Ok(())
}
