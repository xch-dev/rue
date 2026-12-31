//! Small programs for the tests, written out as values.

use clvmr::{Allocator, ClvmFlags, serde::node_to_bytes};
use rue_attack::{AtomShape, Parameter, Shape, Shapes, Target, Value};

use crate::Entrypoint;

pub(crate) fn serialize(program: &Value) -> Vec<u8> {
    let mut allocator = Allocator::new();
    let node = program.to_node(&mut allocator).unwrap();
    node_to_bytes(&allocator, node).unwrap()
}

pub(crate) fn quote(value: Value) -> Value {
    Value::pair(Value::int(1), value)
}

/// An operator, by its opcode, with its operands.
pub(crate) fn op<const N: usize>(code: i128, operands: [Value; N]) -> Value {
    Value::list([Value::int(code)].into_iter().chain(operands))
}

/// An entrypoint of the two programs, with a parameter for each shape, which is curried or not.
pub(crate) fn built(
    reference: &Value,
    other: &Value,
    parameters: &[(AtomShape, bool)],
) -> Entrypoint {
    let mut shapes = Shapes::default();
    let parameters = parameters
        .iter()
        .enumerate()
        .map(|(index, (shape, curried))| Parameter {
            name: format!("p{index}"),
            curried: *curried,
            shape: shapes.add(Shape::Atom(shape.clone())),
        })
        .collect();
    Entrypoint {
        name: "main".to_string(),
        reference_program: serialize(reference),
        other_program: serialize(other),
        target: Target {
            program: Vec::new(),
            flags: ClvmFlags::empty(),
            parameters,
            spread: false,
            shapes,
        },
        examples: Vec::new(),
    }
}
