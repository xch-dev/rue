//! What a comparison run produced, and the report of a comparison.

use rue_attack::Value;

use crate::SolutionKind;

/// What one run of one program on one solution produced.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RunOutcome {
    /// The program returned this value.
    Output(Value),
    /// The program raised or an operator failed.
    Failed,
    /// An operator got a pair for an atom.
    WrongShape,
    /// The program read a value that isn't there: it got an atom for a pair.
    MissingValue,
    /// `clvmr` ran out of memory or stack.
    ResourceLimit,
    /// The run cost more than the limit.
    CostExceeded,
    /// The output is too large to read.
    OutputTooLarge,
    /// The output looks at a function value (a closure), which the two builds may represent
    /// differently.
    FunctionValue,
}

/// Counts of each verdict class for one kind of solution.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct ClassCounts {
    pub same: u64,
    pub different: u64,
    pub allowed_difference: u64,
    pub not_comparable: u64,
    pub inconclusive: u64,
    /// How many runs the reference accepted (produced an output).
    pub accepted: u64,
    /// How many runs the reference refused (failed).
    pub refused: u64,
    /// How many runs both sides produced an output and the outputs were equal. This is what
    /// "same" means when it is stated without qualification: a run where both sides failed
    /// agrees, but no output was compared.
    pub compared_equal: u64,
    /// How many of the allowed differences are runs that only the other side accepted. Not every
    /// one of them is kept in [`EntrypointReport::allowed`], so this is what to decide on.
    pub only_other_accepted: u64,
}

impl ClassCounts {
    pub fn total(&self) -> u64 {
        self.same
            + self.different
            + self.allowed_difference
            + self.not_comparable
            + self.inconclusive
    }
}

/// One solution where the two builds disagreed.
#[derive(Debug, Clone)]
pub struct Difference {
    /// The curried values (owner-chosen parameters).
    pub curried: Vec<Value>,
    /// The solution that shows the difference.
    pub solution: Value,
    /// What the reference (debug) build did.
    pub reference: RunOutcome,
    /// What the other (release) build did.
    pub other: RunOutcome,
    /// Whether the solution was typed, malformed, or a mutation.
    pub kind: SolutionKind,
}

impl Difference {
    /// Whether the reference refused the solution and the other side accepted it.
    pub fn only_other_accepted(&self) -> bool {
        only_other_accepted(&self.reference, &self.other)
    }
}

pub(crate) fn only_other_accepted(reference: &RunOutcome, other: &RunOutcome) -> bool {
    matches!(
        reference,
        RunOutcome::Failed | RunOutcome::WrongShape | RunOutcome::MissingValue
    ) && matches!(other, RunOutcome::Output(_) | RunOutcome::OutputTooLarge)
}

/// The report for one entrypoint.
#[derive(Debug, Clone)]
pub struct EntrypointReport {
    pub name: String,
    pub typed: ClassCounts,
    pub malformed: ClassCounts,
    pub examples: ClassCounts,
    pub differences: Vec<Difference>,
    /// Runs where the sides disagreed in a way that is allowed for malformed solutions: one
    /// side failed with a wrong-shape error or a missing value where the other succeeded. These
    /// are counted in `allowed_difference` and kept here so the caller can show a witness.
    pub allowed: Vec<Difference>,
    /// Whether the reference returned two different outputs across runs.
    pub outputs_vary: bool,
    /// Whether the comparison stopped early because the cost budget ran out.
    pub out_of_cost: bool,
}

impl EntrypointReport {
    pub fn new(name: String) -> Self {
        Self {
            name,
            typed: ClassCounts::default(),
            malformed: ClassCounts::default(),
            examples: ClassCounts::default(),
            differences: Vec::new(),
            allowed: Vec::new(),
            outputs_vary: false,
            out_of_cost: false,
        }
    }

    /// Whether any difference was found that isn't allowed or incomparable.
    pub fn has_unexplained_difference(&self) -> bool {
        self.typed.different > 0 || self.malformed.different > 0 || self.examples.different > 0
    }
}

/// The report of comparing all entrypoints.
#[derive(Debug, Clone, Default)]
pub struct Report {
    pub entrypoints: Vec<EntrypointReport>,
}

impl Report {
    pub fn new() -> Self {
        Self::default()
    }

    /// Whether any entrypoint has an unexplained difference.
    pub fn has_unexplained_difference(&self) -> bool {
        self.entrypoints
            .iter()
            .any(EntrypointReport::has_unexplained_difference)
    }

    /// The entrypoints that accepted no solution at all, across typed, malformed and example
    /// runs.
    pub fn never_accepted(&self) -> Vec<&str> {
        self.entrypoints
            .iter()
            .filter(|ep| {
                ep.typed.accepted == 0 && ep.malformed.accepted == 0 && ep.examples.accepted == 0
            })
            .map(|ep| ep.name.as_str())
            .collect()
    }
}
