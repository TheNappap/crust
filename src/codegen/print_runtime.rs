use std::{ffi::{CStr, c_char}, fmt::{self, Write as _}, io::Write as _};

fn fail(message: &str) -> ! {
    eprintln!("Crust print error: {message}");
    std::process::exit(1)
}

unsafe fn read_string<'a>(pointer: *const c_char) -> &'a str {
    if pointer.is_null() {
        fail("null string");
    }
    unsafe { CStr::from_ptr(pointer) }.to_str().unwrap_or_else(|_| fail("string is not UTF-8"))
}

fn print_format(format: &str, args: &[&dyn fmt::Display], newline: bool) {
    let mut output = String::new();
    let mut cursor = 0;
    let mut next_arg = 0;
    while cursor < format.len() {
        let rest = &format[cursor..];
        if rest.starts_with("{{") || rest.starts_with("}}") {
            output.push(rest.chars().next().unwrap());
            cursor += 2;
        } else if rest.starts_with('{') {
            let end = rest.find('}').unwrap_or_else(|| fail("unclosed format placeholder"));
            let field = &rest[1..end];
            let (index, spec) = field.split_once(':').unwrap_or((field, ""));
            let index = if index.is_empty() {
                let index = next_arg;
                next_arg += 1;
                index
            } else {
                if !index.bytes().all(|byte| byte.is_ascii_digit()) {
                    fail("invalid argument index");
                }
                index.parse::<usize>().unwrap_or_else(|_| fail("invalid argument index"))
            };
            let value = args.get(index).unwrap_or_else(|| fail("missing format argument"));
            format_value(&mut output, *value, spec);
            cursor += end + 1;
        } else if rest.starts_with('}') {
            fail("unmatched closing brace");
        } else {
            let character = rest.chars().next().unwrap();
            output.push(character);
            cursor += character.len_utf8();
        }
    }
    if newline {
        output.push('\n');
    }
    let mut stdout = std::io::stdout().lock();
    stdout.write_all(output.as_bytes()).and_then(|_| stdout.flush())
        .unwrap_or_else(|error| fail(&format!("failed to write output: {error}")));
}

fn format_value(output: &mut String, value: &dyn fmt::Display, spec: &str) {
    let (align, spec) = match spec.as_bytes().first() {
        Some(b'<') => (Some('<'), &spec[1..]),
        Some(b'>') => (Some('>'), &spec[1..]),
        Some(b'^') => (Some('^'), &spec[1..]),
        _ => (None, spec),
    };
    let (width, precision) = match spec.split_once('.') {
        Some((width, precision)) if !precision.is_empty() => (width, Some(parse_number(precision))),
        Some(_) => fail("missing precision"),
        None => (spec, None),
    };
    if width.starts_with('0') {
        fail("unsupported format specification");
    }
    let width = if width.is_empty() { 0 } else { parse_number(width) };
    let result = match (align, precision) {
        (None, None) => write!(output, "{value:width$}"),
        (Some('<'), None) => write!(output, "{value:<width$}"),
        (Some('>'), None) => write!(output, "{value:>width$}"),
        (Some('^'), None) => write!(output, "{value:^width$}"),
        (None, Some(precision)) => write!(output, "{value:width$.precision$}"),
        (Some('<'), Some(precision)) => write!(output, "{value:<width$.precision$}"),
        (Some('>'), Some(precision)) => write!(output, "{value:>width$.precision$}"),
        (Some('^'), Some(precision)) => write!(output, "{value:^width$.precision$}"),
        _ => unreachable!(),
    };
    result.unwrap_or_else(|_| fail("failed to format output"));
}

fn parse_number(number: &str) -> usize {
    if !number.bytes().all(|byte| byte.is_ascii_digit()) {
        fail("unsupported format specification");
    }
    number.parse().unwrap_or_else(|_| fail("format number is too large"))
}
