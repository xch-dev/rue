use rue_diagnostic::Lint;

use crate::{HirLintPass, LintContext, LintInput};

mod brackets;
mod branches;
mod casts;
mod comparisons;
mod conditions;
mod docs;
mod exports;
mod guards;
mod hard_fork;
mod inline_ifs;
mod inline_values;
mod malleable_condition;
mod matches;
mod naming;
mod narrowing;
mod operators;
mod passthrough_conditions;
mod prelude;
mod recursion;
mod returns;
mod shadowing;
mod singleton_parity;
mod solution;
mod statements;
mod struct_spreads;
mod syntax;
mod unbound_announcement;
mod unchecked_recreate;
mod unchecked_shape;
mod unions;
mod unreachable;
mod unsigned_fee;
mod unused;
mod unused_fields;

pub use casts::{BytesAsInt, bytes_as_int};
pub(crate) use unused::live_declarations;

/// A lint pass that runs once over the [`LintInput`], such as the syntax trees or the declaration
/// graph, rather than over each node of the HIR.
pub(crate) struct InputPass {
    /// The lints the pass can report, so that it can be skipped if they're all allowed.
    pub(crate) lints: &'static [Lint],
    pub(crate) run: fn(&mut LintContext<'_>, &LintInput<'_>),
}

pub(crate) const INPUT_PASSES: &[InputPass] = &[
    InputPass {
        lints: syntax::LINTS,
        run: syntax::check,
    },
    InputPass {
        lints: unused::LINTS,
        run: unused::check,
    },
    InputPass {
        lints: exports::LINTS,
        run: exports::check,
    },
    InputPass {
        lints: docs::LINTS,
        run: docs::check,
    },
    InputPass {
        lints: naming::LINTS,
        run: naming::check,
    },
    InputPass {
        lints: shadowing::LINTS,
        run: shadowing::check,
    },
    InputPass {
        lints: prelude::LINTS,
        run: prelude::check,
    },
    InputPass {
        lints: matches::LINTS,
        run: matches::check,
    },
    InputPass {
        lints: narrowing::LINTS,
        run: narrowing::check,
    },
    InputPass {
        lints: struct_spreads::LINTS,
        run: struct_spreads::check,
    },
    InputPass {
        lints: brackets::LINTS,
        run: brackets::check,
    },
    InputPass {
        lints: unions::LINTS,
        run: unions::check,
    },
    InputPass {
        lints: unchecked_shape::LINTS,
        run: unchecked_shape::check,
    },
    InputPass {
        lints: malleable_condition::LINTS,
        run: malleable_condition::check,
    },
    InputPass {
        lints: passthrough_conditions::LINTS,
        run: passthrough_conditions::check,
    },
    InputPass {
        lints: unbound_announcement::LINTS,
        run: unbound_announcement::check,
    },
    InputPass {
        lints: unchecked_recreate::LINTS,
        run: unchecked_recreate::check,
    },
    InputPass {
        lints: singleton_parity::LINTS,
        run: singleton_parity::check,
    },
    InputPass {
        lints: unsigned_fee::LINTS,
        run: unsigned_fee::check,
    },
];

/// Every [`HirLintPass`], which all run during the same walk over the HIR.
pub(crate) fn hir_passes<'a>(input: &'a LintInput<'_>) -> Vec<Box<dyn HirLintPass + 'a>> {
    vec![
        Box::new(operators::UnnecessaryPlus),
        Box::new(casts::UnnecessaryCast),
        Box::new(guards::UnnecessaryGuard),
        Box::new(conditions::ConstantCondition),
        Box::new(statements::UnusedValue),
        Box::new(inline_ifs::InlineIfMayRaise::default()),
        Box::new(inline_ifs::InlineMatchMayRaise::new(input)),
        Box::new(inline_ifs::BoolOperatorMayRaise),
        Box::new(inline_values::InlineValueMayFail::new(input)),
        Box::new(returns::UnnecessaryReturn),
        Box::new(unreachable::UnreachableCode::default()),
        Box::new(comparisons::SelfComparison),
        Box::new(comparisons::BoolComparison),
        Box::new(branches::IdenticalBranches),
        Box::new(branches::DuplicateCondition),
        Box::new(branches::NeedlessBool),
        Box::new(branches::NegatedCondition),
        Box::new(branches::ManualAssert),
        Box::new(hard_fork::NeedlessKeccak256Verify::new(input)),
        Box::new(hard_fork::ManualSha256tree::new(input)),
        Box::new(statements::DebugStatement),
        Box::new(statements::NeedlessLetReturn),
        Box::new(casts::BytesIntConfusion),
        Box::new(recursion::UnconditionalRecursion),
        Box::new(unused_fields::UnusedStructField::new(input)),
    ]
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The lints that are reported while applying lint levels, rather than by a pass.
    const LEVEL_LINTS: &[Lint] = &[Lint::UnknownLint, Lint::UnfulfilledLintExpectation];

    /// Every lint must be reported by exactly one pass, so that a pass isn't skipped while one of
    /// its lints is enabled, and so that a new lint can't be added without being reported.
    #[test]
    fn every_lint_is_reported_by_one_pass() {
        let mut lints = LEVEL_LINTS.to_vec();

        for pass in INPUT_PASSES {
            lints.extend(pass.lints);
        }

        let entrypoints = std::collections::HashSet::new();
        let solution_entrypoints = std::collections::HashSet::new();
        let input = LintInput::new(
            crate::LintSites::default(),
            Vec::new(),
            &entrypoints,
            &solution_entrypoints,
            false,
            &rue_options::CompilerOptions::default(),
        );

        for pass in hir_passes(&input) {
            lints.extend(pass.lints());
        }

        lints.sort();

        let mut expected = Lint::ALL.to_vec();
        expected.sort();

        assert_eq!(lints, expected);
    }
}
