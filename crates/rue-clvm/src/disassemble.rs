use clvmr::{Allocator, NodePtr, SExp};
use num_bigint::BigInt;

use crate::operator_name_for;

/// The largest atom that is written as a decimal integer. Larger atoms are usually hashes or
/// keys rather than numbers, so they are written as hex instead.
const MAX_DECIMAL_LEN: usize = 8;

/// The shortest atom that is written as a string. Shorter atoms are usually small integers.
const MIN_STRING_LEN: usize = 3;

/// Converts a CLVM program from before hard fork 2 to its textual representation.
///
/// The first item of every list is written as an operator keyword where possible. This includes
/// quoted values, since programs often quote code to run later.
pub fn disassemble_program(allocator: &Allocator, node: NodePtr) -> String {
    disassemble_program_for(allocator, node, false)
}

/// Converts a CLVM program to its textual representation, like [`disassemble_program`], with the
/// keywords of programs from after hard fork 2 if `hard_fork_2` is set (see
/// [`HARD_FORK_2_OPERATORS`](crate::HARD_FORK_2_OPERATORS)).
pub fn disassemble_program_for(allocator: &Allocator, node: NodePtr, hard_fork_2: bool) -> String {
    let mut output = String::new();
    write_program(allocator, node, hard_fork_2, &mut output);
    output
}

/// Converts a CLVM value to its textual representation, without any operator keywords.
pub fn disassemble_value(allocator: &Allocator, node: NodePtr) -> String {
    let mut output = String::new();
    write_value(allocator, node, &mut output);
    output
}

fn write_program(allocator: &Allocator, node: NodePtr, hard_fork_2: bool, output: &mut String) {
    let SExp::Pair(operator, args) = allocator.sexp(node) else {
        write_atom(allocator.atom(node).as_ref(), output);
        return;
    };

    let name = match allocator.sexp(operator) {
        SExp::Atom => operator_name_for(allocator.atom(operator).as_ref(), hard_fork_2),
        SExp::Pair(..) => None,
    };

    output.push('(');

    match name {
        Some(name) => output.push_str(name),
        None => write_program(allocator, operator, hard_fork_2, output),
    }

    write_rest(
        allocator,
        args,
        &mut |allocator, item, output| write_program(allocator, item, hard_fork_2, output),
        output,
    );
}

fn write_value(allocator: &Allocator, node: NodePtr, output: &mut String) {
    let SExp::Pair(first, rest) = allocator.sexp(node) else {
        write_atom(allocator.atom(node).as_ref(), output);
        return;
    };

    output.push('(');
    write_value(allocator, first, output);
    write_rest(allocator, rest, &mut write_value, output);
}

/// Writes the items after the first in a list, then the closing parenthesis.
fn write_rest(
    allocator: &Allocator,
    mut rest: NodePtr,
    write_item: &mut dyn FnMut(&Allocator, NodePtr, &mut String),
    output: &mut String,
) {
    loop {
        match allocator.sexp(rest) {
            SExp::Pair(item, next) => {
                output.push(' ');
                write_item(allocator, item, output);
                rest = next;
            }
            SExp::Atom => {
                if !allocator.atom(rest).as_ref().is_empty() {
                    output.push_str(" . ");
                    write_item(allocator, rest, output);
                }
                break;
            }
        }
    }

    output.push(')');
}

fn write_atom(atom: &[u8], output: &mut String) {
    if atom.is_empty() {
        output.push_str("()");
    } else if atom.len() >= MIN_STRING_LEN && is_printable(atom) {
        output.push('"');
        for &byte in atom {
            if byte == b'"' || byte == b'\\' {
                output.push('\\');
            }
            output.push(byte as char);
        }
        output.push('"');
    } else if atom.len() <= MAX_DECIMAL_LEN && is_canonical_int(atom) {
        output.push_str(&BigInt::from_signed_bytes_be(atom).to_string());
    } else {
        output.push_str("0x");
        output.push_str(&hex::encode(atom));
    }
}

fn is_printable(atom: &[u8]) -> bool {
    atom.iter()
        .all(|&byte| byte == b' ' || byte.is_ascii_graphic())
}

/// Whether an atom is the minimal encoding of a signed integer. Zero is encoded as nil, so a
/// lone zero byte is not canonical.
fn is_canonical_int(atom: &[u8]) -> bool {
    match atom {
        [] | [0x00] => false,
        [0x00, second, ..] => second & 0x80 != 0,
        [0xff, second, ..] => second & 0x80 == 0,
        _ => true,
    }
}

#[cfg(test)]
mod tests {
    use crate::assemble;

    use super::*;

    #[test]
    fn test_atoms() {
        let mut a = Allocator::new();

        let cases: &[(&[u8], &str)] = &[
            (&[], "()"),
            (&[0x01], "1"),
            (&[0x7f], "127"),
            (&[0x80], "-128"),
            (&[0xff], "-1"),
            (&[0x00], "0x00"),
            (&[0x00, 0x80], "128"),
            (&[0x00, 0x7f], "0x007f"),
            (&[0xff, 0x7f], "-129"),
            (&[0xff, 0x80], "0xff80"),
            (&[0x0f, 0x42, 0x40], "1000000"),
            (
                &[0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff],
                "9223372036854775807",
            ),
            (
                &[0x00, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00],
                "0x008000000000000000",
            ),
            (b"hi", "26729"),
            (b"abc", "\"abc\""),
            (b"a\"b", "\"a\\\"b\""),
            (b"a\\b", "\"a\\\\b\""),
            (b"a\nb", "6359650"),
            (&[0x00, 0x0a, 0x62], "0x000a62"),
            (&[0x13, 0xd6, 0x1f, 0x00], "332799744"),
        ];

        for (atom, expected) in cases {
            let node = a.new_atom(atom).unwrap();
            assert_eq!(disassemble_value(&a, node), *expected);
            assert_eq!(disassemble_program(&a, node), *expected);
        }
    }

    #[test]
    fn test_program() {
        let mut a = Allocator::new();

        let cases = [
            ("(2 (1 . 1) 1)", "(a (q . 1) 1)"),
            ("(2 (1 2 3) 1)", "(a (q 2 3) 1)"),
            ("(1 (2 3) . 4)", "(q (a 3) . 4)"),
            (
                "(3 (9 2 5) (1 . 100) (1 . 200))",
                "(i (= 2 5) (q . 100) (q . 200))",
            ),
            ("(64 2 3)", "(64 2 3)"),
            ("((4 2 3) 2)", "((c 2 3) 2)"),
            ("(\"debug_print\" 2)", "(\"debug_print\" 2)"),
        ];

        for (input, expected) in cases {
            let node = assemble(&mut a, input).unwrap();
            assert_eq!(disassemble_program(&a, node), expected);
        }
    }

    // After hard fork 2, the secp keywords stand for the one byte opcodes, and the four byte
    // opcodes are written as numbers
    #[test]
    fn test_hard_fork_2_program() {
        let mut a = Allocator::new();

        let cases = [
            ("(64 2 5 11)", "(secp256k1_verify 2 5 11)"),
            ("(65 2 5 11)", "(secp256r1_verify 2 5 11)"),
            ("(0x13d61f00 2 5 11)", "(332799744 2 5 11)"),
            ("(0x1c3a8f00 2 5 11)", "(473599744 2 5 11)"),
            ("(63 2)", "(sha256tree 2)"),
            ("(2 (1 . 1) 1)", "(a (q . 1) 1)"),
        ];

        for (input, expected) in cases {
            let node = assemble(&mut a, input).unwrap();
            assert_eq!(disassemble_program_for(&a, node, true), expected);
        }

        let node = assemble(&mut a, "(63 2)").unwrap();
        assert_eq!(disassemble_program(&a, node), "(sha256tree 2)");
    }

    #[test]
    fn test_value() {
        let mut a = Allocator::new();
        let node = assemble(&mut a, "(2 (1 . 1) 3 . 4)").unwrap();
        assert_eq!(disassemble_value(&a, node), "(2 (1 . 1) 3 . 4)");
    }

    #[test]
    fn test_long_list() {
        let mut a = Allocator::new();
        let mut list = NodePtr::NIL;
        for _ in 0..100_000 {
            let item = a.new_small_number(2).unwrap();
            list = a.new_pair(item, list).unwrap();
        }
        let output = disassemble_program(&a, list);
        assert!(output.starts_with("(a 2 2"));
        assert!(output.ends_with(" 2)"));
    }
}
