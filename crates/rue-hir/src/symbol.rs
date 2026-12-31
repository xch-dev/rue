use std::fmt;

use id_arena::Id;
use rue_diagnostic::Name;
use rue_types::TypeId;

use crate::{HirId, ScopeId, Value};

pub type SymbolId = Id<Symbol>;

#[derive(Debug, Clone)]
pub enum Symbol {
    Unresolved,
    Module(ModuleSymbol),
    Function(FunctionSymbol),
    Builtin(Builtin),
    Parameter(ParameterSymbol),
    Constant(ConstantSymbol),
    Binding(BindingSymbol),
}

impl Symbol {
    pub fn name(&self) -> Option<Name> {
        match self {
            Self::Unresolved => None,
            Self::Module(module) => module.name.clone(),
            Self::Function(function) => function.name.clone(),
            Self::Builtin(builtin) => Some(Name::new(builtin.to_string(), None)),
            Self::Parameter(parameter) => parameter.name.clone(),
            Self::Constant(constant) => constant.name.clone(),
            Self::Binding(binding) => binding.name.clone(),
        }
    }

    /// The value of an `inline` binding or constant, which is evaluated where it's referenced.
    pub fn inline_value(&self) -> Option<HirId> {
        match self {
            Self::Binding(binding) if binding.inline => Some(binding.value.hir),
            Self::Constant(constant) if constant.inline => Some(constant.value.hir),
            Self::Binding(_)
            | Self::Constant(_)
            | Self::Unresolved
            | Self::Module(_)
            | Self::Function(_)
            | Self::Builtin(_)
            | Self::Parameter(_) => None,
        }
    }
}

#[derive(Debug, Clone)]
pub struct ModuleSymbol {
    pub name: Option<Name>,
    pub scope: ScopeId,
    /// The module that an inline module is declared in (inline or a file). An inline module's
    /// scope isn't in that module's scope, since it doesn't see the items of the module it's in.
    pub parent: Option<SymbolId>,
    pub declarations: ModuleDeclarations,
}

#[derive(Debug, Default, Clone)]
pub struct ModuleDeclarations {
    pub types: Vec<(TypeId, ScopeId)>,
    pub symbols: Vec<SymbolId>,
    pub modules: Vec<SymbolId>,
}

#[derive(Debug, Clone)]
pub struct FunctionSymbol {
    pub name: Option<Name>,
    pub ty: TypeId,
    pub scope: ScopeId,
    pub vars: Vec<TypeId>,
    pub parameters: Vec<SymbolId>,
    pub nil_terminated: bool,
    pub return_type: TypeId,
    pub body: HirId,
    pub kind: FunctionKind,
}

impl FunctionSymbol {
    /// The parameters that each take a single argument, which is all of them unless the last one
    /// is a rest parameter, which takes the remaining arguments as a list.
    pub fn fixed_parameters(&self) -> &[SymbolId] {
        if self.nil_terminated {
            &self.parameters
        } else {
            &self.parameters[..self.parameters.len().saturating_sub(1)]
        }
    }

    /// The parameter that the argument at the index of a call is passed for. The arguments after
    /// the fixed parameters are all put in a list for the last one.
    pub fn argument_parameter(&self, index: usize) -> Option<SymbolId> {
        let fixed = self.fixed_parameters();
        fixed
            .get(index)
            .or_else(|| self.parameters.get(fixed.len()))
            .copied()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FunctionKind {
    /// The function a `for` expression is compiled to, which goes through a list by calling
    /// itself, or through several lists together, with a parameter for each. It's defined where
    /// it's called, inside the function the expression is in, whose values it captures.
    Loop,
    BinaryTree,
    Sequential,
    External,
    Inline,
}

#[derive(Debug, Clone)]
pub struct ParameterSymbol {
    pub name: Option<Name>,
    pub ty: TypeId,
    /// Whether the parameter is marked `#[curried]`, so its value is fixed when the coin is
    /// created rather than chosen by whoever provides the solution. Only meaningful on the
    /// parameters of an entrypoint; analyses treat every unmarked one as attacker-controlled.
    /// It never changes the compiled program. The flag holds for the program's initial arguments
    /// only: when the entrypoint calls itself, the arguments it passes are unchecked like any
    /// other call's.
    pub curried: bool,
}

#[derive(Debug, Clone)]
pub struct ConstantSymbol {
    pub name: Option<Name>,
    pub value: Value,
    pub inline: bool,
}

#[derive(Debug, Clone)]
pub struct BindingSymbol {
    pub name: Option<Name>,
    pub value: Value,
    pub inline: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Builtin {
    Sha256 { inline: bool },
    Keccak256 { inline: bool },
    Sha256Tree,
    Concat,
    CoinId,
    Sum,
    Difference,
    Product,
    Divmod,
    Modpow,
    Any,
    All,
    PubkeyForExp,
    G1Sum,
    G1Difference,
    G2Sum,
    G2Difference,
    G1Map,
    G2Map,
    BlsPairingIdentity,
    BlsVerify,
    Secp256K1Verify,
    Secp256R1Verify,
    Keccak256Verify,
}

impl Builtin {
    /// Human readable signatures for each of the ways this builtin can be called, used for
    /// documentation. Builtins are type checked specially, so they don't have a function type.
    pub fn signatures(&self) -> &'static [&'static str] {
        match self {
            Self::Sha256 { inline: false } | Self::Keccak256 { inline: false } => &[
                "(value: Bytes) -> Bytes32",
                "(...values: List<Bytes>) -> Bytes32",
            ],
            Self::Sha256 { inline: true } | Self::Keccak256 { inline: true } => {
                &["(value: Bytes) -> Bytes32"]
            }
            Self::Sha256Tree => &["(value: Any) -> Bytes32"],
            Self::Concat => &["(values: List<Bytes>) -> Bytes"],
            Self::CoinId => {
                &["(parent_coin_id: Bytes, puzzle_hash: Bytes, amount: Int) -> Bytes32"]
            }
            Self::Sum | Self::Difference | Self::Product => &["(values: List<Int>) -> Int"],
            Self::Divmod => &["(numerator: Int, denominator: Int) -> (Int, Int)"],
            Self::Modpow => &["(base: Int, exponent: Int, modulus: Int) -> Int"],
            Self::Any | Self::All => &["(values: List<Bool>) -> Bool"],
            Self::PubkeyForExp => &["(exponent: Int | Bytes32) -> PublicKey"],
            Self::G1Sum | Self::G1Difference => &["(values: List<PublicKey>) -> PublicKey"],
            Self::G2Sum | Self::G2Difference => &["(values: List<Signature>) -> Signature"],
            Self::G1Map => &[
                "(data: Bytes) -> PublicKey",
                "(data: Bytes, dst: Bytes) -> PublicKey",
            ],
            Self::G2Map => &[
                "(data: Bytes) -> Signature",
                "(data: Bytes, dst: Bytes) -> Signature",
            ],
            Self::BlsPairingIdentity => &[
                "(g1: PublicKey, g2: Signature, ...) -> nil",
                "(...pairs: AlternatingList<PublicKey, Signature>) -> nil",
            ],
            Self::BlsVerify => &[
                "(signature: Signature, public_key: PublicKey, message: Bytes, ...) -> nil",
                "(signature: Signature, ...pairs: AlternatingList<PublicKey, Bytes>) -> nil",
            ],
            Self::Secp256K1Verify => {
                &["(public_key: K1PublicKey, message_hash: Bytes32, signature: K1Signature) -> nil"]
            }
            Self::Secp256R1Verify => {
                &["(public_key: R1PublicKey, message_hash: Bytes32, signature: R1Signature) -> nil"]
            }
            Self::Keccak256Verify => &["(value: Bytes, hash: Bytes32) -> nil"],
        }
    }
}

impl fmt::Display for Builtin {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{}",
            match self {
                Self::Sha256 { inline } =>
                    if *inline {
                        "sha256_inline"
                    } else {
                        "sha256"
                    },
                Self::Keccak256 { inline } =>
                    if *inline {
                        "keccak256_inline"
                    } else {
                        "keccak256"
                    },
                Self::Sha256Tree => "sha256tree",
                Self::Concat => "concat",
                Self::CoinId => "coinid",
                Self::Sum => "sum",
                Self::Difference => "difference",
                Self::Product => "product",
                Self::Divmod => "divmod",
                Self::Modpow => "modpow",
                Self::Any => "any",
                Self::All => "all",
                Self::PubkeyForExp => "pubkey_for_exp",
                Self::G1Sum => "g1_sum",
                Self::G1Difference => "g1_difference",
                Self::G2Sum => "g2_sum",
                Self::G2Difference => "g2_difference",
                Self::G1Map => "g1_map",
                Self::G2Map => "g2_map",
                Self::BlsPairingIdentity => "bls_pairing_identity",
                Self::BlsVerify => "bls_verify",
                Self::Secp256K1Verify => "secp256k1_verify",
                Self::Secp256R1Verify => "secp256r1_verify",
                Self::Keccak256Verify => "keccak256_verify",
            }
        )
    }
}
