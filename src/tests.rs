use std::{
    env, fs,
    path::PathBuf,
    process::{Command, Output},
    sync::atomic::{AtomicUsize, Ordering},
    time::{SystemTime, UNIX_EPOCH},
};

use crate::{codegen, parser, std_lib::StdLib, type_check};

static NEXT_TEST: AtomicUsize = AtomicUsize::new(0);

struct TestDirectory(PathBuf);

impl Drop for TestDirectory {
    fn drop(&mut self) {
        for name in ["driver.rs", "program.o", "print.lib", "libprint.a", "program.exe", "program", "program.pdb"] {
            if let Err(error) = fs::remove_file(self.0.join(name))
                && error.kind() != std::io::ErrorKind::NotFound
            {
                eprintln!("Failed to remove test file {name}: {error}");
            }
        }
        if let Err(error) = fs::remove_dir(&self.0) {
            eprintln!("Failed to remove test directory {}: {error}", self.0.display());
        }
    }
}

const DRIVER: &str = r#"
    unsafe extern "C" { fn test_entry(); }
    fn main() { unsafe { test_entry(); } }
"#;

fn run(source: &str) -> String {
    let output = run_output(source);
    assert!(output.status.success(), "Test program failed:\nstdout: {}\nstderr: {}", String::from_utf8_lossy(&output.stdout), String::from_utf8_lossy(&output.stderr));
    String::from_utf8(output.stdout).expect("Test output is not UTF-8").replace("\r\n", "\n")
}

fn run_output(source: &str) -> Output {
    let unique = SystemTime::now().duration_since(UNIX_EPOCH).expect("System clock before epoch").as_nanos();
    let sequence = NEXT_TEST.fetch_add(1, Ordering::Relaxed);
    let dir = env::temp_dir().join(format!("compiler-test-{}-{unique}-{sequence}", std::process::id()));
    fs::create_dir(&dir).expect("Failed to create test directory");
    let dir = TestDirectory(dir);
    let object = dir.0.join("program.o");
    let print_library = dir.0.join(if cfg!(target_env = "msvc") { "print.lib" } else { "libprint.a" });
    let driver = dir.0.join("driver.rs");
    let executable = dir.0.join(format!("program{}", env::consts::EXE_SUFFIX));

    let mut tree = parser::parse(source).expect("Failed to parse test program");
    tree.add_lib(&StdLib::new());
    type_check::type_check(&mut tree).expect("Failed to type-check test program");
    let (program, bridge) = codegen::compile(tree).expect("Failed to compile test program");
    fs::write(&object, program).expect("Failed to write test object");
    codegen::print_bridge::compile(&bridge, &print_library).expect("Failed to compile print bridge");
    fs::write(&driver, DRIVER).expect("Failed to write test driver");

    let mut command = Command::new("rustc");
    command.arg("--edition=2024")
        .arg(&driver)
        .arg("-C").arg(format!("link-arg={}", object.display()))
        .arg("-C").arg(format!("link-arg={}", print_library.display()));
    let link = command
        .arg("-o").arg(&executable)
        .current_dir(&dir.0)
        .output().expect("Failed to run rustc for test driver");
    assert!(link.status.success(), "Test driver compilation failed:\n{}", String::from_utf8_lossy(&link.stderr));

    Command::new(&executable).output().expect("Failed to run test program")
}

const DATA: &str = r#"
    struct Data { a: int, b: int, arr: [int; 2], }
    impl Data {
        fn new() -> Data { return .Data{a: 88, b: 99, arr: [65, 66]}; }
        fn a(self) -> int { return self.a; }
    }
"#;

const OPTION: &str = r#"
    enum Option { None, Some, }
    impl Option {
        fn some_func(self) -> string { return "ENUM METHOD!"; }
    }
"#;

#[test]
fn basic_expressions_and_nested_functions() {
    let source = [DATA, r#"
        fn plus_one(a: int, b: int) -> int { a + b + 1 }
        fn test_entry() {
            fn f2(): println "one liner";
            call! f2();
            if true!: println "if one liner"
            else: println "else one liner";
            if true! {
                let var = "The number: ";
                let var2 = 2. + 3.;
                let concat = "first" + "second";
                let false = false!;
                print var;
                print "{}", .plus_one(2, 3);
                println "{:.2}", var2;
                println "one word {}", "second word";
                println "concat string: {}", concat;
                let left = "left";
                let joined = left + "right";
                println "concat keeps operands: {} {}", left, joined;
                println "bool: {}", !false;
            } else {
                return;
            }
            println "{} {} {} {} {} {}", "Operations:", 6/3, 5*6, 4+4, 34-35, 5*-4 - --9/3;
            println "Left to right: {} {} {} {}", 10 - 4 - 3, 100 / 10 / 2, 2 - 3 + 4, .Data::new().a() - 8 - 70;
            println "Comparisons: {} {} {} {}", true! != false!, "abc" < "abd", "a" == "a", [1, 2] == [1, 2];
        }
    "#].concat();
    assert_eq!(run(&source), concat!(
        "one liner\n",
        "if one liner\n",
        "The number: 65.00\n",
        "one word second word\n",
        "concat string: firstsecond\n",
        "concat keeps operands: left leftright\n",
        "bool: true\n",
        "Operations: 2 30 8 -1 -23\n",
        "Left to right: 3 5 3 10\n",
        "Comparisons: true true true true\n",
    ));
}

#[test]
fn loops_arrays_and_iterator_transforms() {
    let source = [DATA, r#"
        fn test_entry() {
            let add = 0;
            while add < 100 {
                println "{} {}", add, add == 50;
                mut add = 25 + add;
            }
            let arr = [[2,3], [4,5], [6,7]];
            let row = 1;
            mut .arr[row] = [8,9];
            mut .arr[2][1] = 12;
            println "array[1][0]: {}", .arr[1][0];
            println "array[2][1]: {}", .arr[2][1];
            println "Data.arr[0]: {}", .Data::new().arr[0];
            iter 0..3 => for i: if i == 1 {
                iter arr => for i {
                    println "iter array {} {}", i;
                }
            }
            let folded_range = iter 3..7
                map x: x+2
                map y: y*2
                filter z: z<14
                fold 0, acc, w {
                    println "transformed range {}", w;
                    acc+w
                }
            println "folded range {}", folded_range;
        }
    "#].concat();
    assert_eq!(run(&source), concat!(
        "0 false\n", "25 false\n", "50 true\n", "75 false\n",
        "array[1][0]: 8\n", "array[2][1]: 12\n", "Data.arr[0]: 65\n",
        "iter array 2 3\n", "iter array 8 9\n", "iter array 6 12\n",
        "transformed range 10\n", "transformed range 12\n", "folded range 22\n",
    ));
}

#[test]
fn group_expressions() {
    let source = r#"
        fn test_entry() {
            {
                let group = {
                    let a = 8;
                    let b = a + 5;
                    b
                }
                println "group result: {}", group;
            }
        }
    "#;
    assert_eq!(run(source), "group result: 13\n");
}

#[test]
fn custom_data_and_mutation() {
    let source = [DATA, OPTION, r#"
        fn custom_data(data: Data) {
            mut data.b = 333;
            mut .data.arr[1] = 4;
            println "custom data member a: {}", data.a;
            println "custom data member b: {}", data.b;
            println "custom data member arr: [{}, {}]", data.arr;
            let variant = .Option::None;
            println "enum variant None: {}", variant;
            mut variant = .Option::Some;
            println "enum variant Some: {}", variant;
            if variant == .Option::Some {
                println "if enum variant Some: {}", variant;
            }
        }
        fn test_entry() { .custom_data(.Data{a: 15, b: 41, arr: [2,3]}); }
    "#].concat();
    assert_eq!(run(&source), concat!(
        "custom data member a: 15\n", "custom data member b: 333\n",
        "custom data member arr: [2, 4]\n", "enum variant None: 0\n",
        "enum variant Some: 1\n", "if enum variant Some: 1\n",
    ));
}

#[test]
fn methods_and_traits() {
    let source = [DATA, OPTION, r#"
        trait Num {
            fn num() -> int;
            fn double_num(self) -> int { return self.num() * self.num(); }
        }
        impl Num for Data {
            fn num(self) -> int { return self.a + self.b; }
        }
        fn test_entry() {
            println "full fn method a(): {}", .Data::a(.Data::new());
            println "method call a(): {}", .Data::new().a();
            println "static fn data member b: {}", .Data::new().b;
            let option = .Option::Some;
            println "What is this? {}", option.some_func();
            let data = .Data::new();
            println "trait method call num(): {}", data.num();
            println "trait method call double_num(): {}", data.double_num();
        }
    "#].concat();
    assert_eq!(run(&source), concat!(
        "full fn method a(): 88\n", "method call a(): 88\n",
        "static fn data member b: 99\n", "What is this? ENUM METHOD!\n",
        "trait method call num(): 187\n", "trait method call double_num(): 34969\n",
    ));
}

#[test]
fn enum_pattern_matching() {
    let source = [OPTION, r#"
        fn test_entry() {
            let opt = .Option::Some;
            match opt {
                case Option::Some: println "matched Some!";
                case Option::None: println "matched None!";
                case _: println "default case!";
            }
        }
    "#].concat();
    assert_eq!(run(&source), "matched Some!\n");
}

#[test]
fn print_formats_boolean_arguments() {
    let source = r#"fn test_entry() { println "{} {} {}", true!, false!, 2 < 1; }"#;
    assert_eq!(run(source), "true false false\n");
}

#[test]
fn print_formats_dynamic_strings_and_arguments() {
    let source = r#"
        fn test_entry() {
            let format = "{{{1:>8.2}}} {0} {2}";
            println format, "ok", 3.5, true!;
            println "{1} {0} {}", 1234567890123, 42;
            println "{:<5}|{:^5}|{:>5}", "a", "b", "c";
            print "no newline";
            println;
            println "{} {:.1} {} {} {:.1} {} {} {:.1} {}", 1, 2.5, "a", 3, 4.5, "b", 5, 6.5, "c";
        }
    "#;
    assert_eq!(run(source), concat!(
        "{    3.50} ok true\n",
        "42 1234567890123 1234567890123\n",
        "a    |  b  |    c\n",
        "no newline\n",
        "1 2.5 a 3 4.5 b 5 6.5 c\n",
    ));
}

#[test]
fn print_reports_invalid_dynamic_formats() {
    for (format, expected) in [
        ("{", "unclosed format placeholder"),
        ("}", "unmatched closing brace"),
        ("{1}", "missing format argument"),
        ("{:?}", "unsupported format specification"),
        ("{:05}", "unsupported format specification"),
    ] {
        let source = format!(r#"fn test_entry() {{ let format = "{format}"; println format, 1; }}"#);
        let output = run_output(&source);
        assert!(!output.status.success());
        assert!(String::from_utf8_lossy(&output.stderr).contains(expected));
        assert!(output.stdout.is_empty());
    }
}

#[test]
fn print_evaluates_arguments_once_in_order() {
    let source = r#"
        fn value(n: int) -> int {
            print "<{}>", n;
            n
        }
        fn test_entry() {
            println "{} {}", .value(1), .value(2);
        }
    "#;
    assert_eq!(run(source), "<1><2>1 2\n");
}
