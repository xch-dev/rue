/// The atom and name of every CLVM operator that has a textual keyword and is written the same way
/// before and after hard fork 2. The others are in [`PRE_HARD_FORK_2_OPERATORS`] and
/// [`HARD_FORK_2_OPERATORS`].
pub const OPERATORS: &[(&[u8], &str)] = &[
    (&[0x01], "q"),
    (&[0x02], "a"),
    (&[0x03], "i"),
    (&[0x04], "c"),
    (&[0x05], "f"),
    (&[0x06], "r"),
    (&[0x07], "l"),
    (&[0x08], "x"),
    (&[0x09], "="),
    (&[0x0a], ">s"),
    (&[0x0b], "sha256"),
    (&[0x0c], "substr"),
    (&[0x0d], "strlen"),
    (&[0x0e], "concat"),
    (&[0x10], "+"),
    (&[0x11], "-"),
    (&[0x12], "*"),
    (&[0x13], "/"),
    (&[0x14], "divmod"),
    (&[0x15], ">"),
    (&[0x16], "ash"),
    (&[0x17], "lsh"),
    (&[0x18], "logand"),
    (&[0x19], "logior"),
    (&[0x1a], "logxor"),
    (&[0x1b], "lognot"),
    (&[0x1d], "point_add"),
    (&[0x1e], "pubkey_for_exp"),
    (&[0x20], "not"),
    (&[0x21], "any"),
    (&[0x22], "all"),
    (&[0x24], "softfork"),
    (&[0x30], "coinid"),
    (&[0x31], "g1_subtract"),
    (&[0x32], "g1_multiply"),
    (&[0x33], "g1_negate"),
    (&[0x34], "g2_add"),
    (&[0x35], "g2_subtract"),
    (&[0x36], "g2_multiply"),
    (&[0x37], "g2_negate"),
    (&[0x38], "g1_map"),
    (&[0x39], "g2_map"),
    (&[0x3a], "bls_pairing_identity"),
    (&[0x3b], "bls_verify"),
    (&[0x3c], "modpow"),
    (&[0x3d], "%"),
    (&[0x3e], "keccak256"),
    (&[0x3f], "sha256tree"),
];

/// The keywords that stand for a different atom before hard fork 2 than after it: the secp
/// operators, as the four byte opcodes that encode their cost.
pub const PRE_HARD_FORK_2_OPERATORS: &[(&[u8], &str)] = &[
    (&[0x13, 0xd6, 0x1f, 0x00], "secp256k1_verify"),
    (&[0x1c, 0x3a, 0x8f, 0x00], "secp256r1_verify"),
];

/// The keywords that stand for a different atom after hard fork 2 than before it. Hard fork 2 makes
/// the secp operators available as the one byte opcodes 64 and 65, which Rue compiles them to then,
/// so the keywords stand for those. The four byte opcodes still work, but they're written as atoms,
/// so that each keyword stands for one atom and text is still read back as the same program.
pub const HARD_FORK_2_OPERATORS: &[(&[u8], &str)] =
    &[(&[0x40], "secp256k1_verify"), (&[0x41], "secp256r1_verify")];

/// The keywords for programs from before hard fork 2, or after it if `hard_fork_2` is set.
pub fn operators(hard_fork_2: bool) -> impl Iterator<Item = (&'static [u8], &'static str)> {
    let target = if hard_fork_2 {
        HARD_FORK_2_OPERATORS
    } else {
        PRE_HARD_FORK_2_OPERATORS
    };

    OPERATORS.iter().chain(target).copied()
}

/// The keyword for the atom in programs from before hard fork 2.
pub fn operator_name(atom: &[u8]) -> Option<&'static str> {
    operator_name_for(atom, false)
}

/// The atom of the keyword in programs from before hard fork 2.
pub fn operator_atom(name: &str) -> Option<&'static [u8]> {
    operator_atom_for(name, false)
}

/// The keyword for the atom, in programs from after hard fork 2 if `hard_fork_2` is set.
pub fn operator_name_for(atom: &[u8], hard_fork_2: bool) -> Option<&'static str> {
    operators(hard_fork_2)
        .find(|(value, _)| *value == atom)
        .map(|(_, name)| name)
}

/// The atom of the keyword, in programs from after hard fork 2 if `hard_fork_2` is set.
pub fn operator_atom_for(name: &str, hard_fork_2: bool) -> Option<&'static [u8]> {
    operators(hard_fork_2)
        .find(|(_, value)| *value == name)
        .map(|(atom, _)| atom)
}

#[cfg(test)]
mod tests {
    use super::*;

    // Each keyword stands for one atom and each atom has at most one keyword, for both targets,
    // so text is read back as the same program
    #[test]
    fn keywords_are_one_to_one() {
        for hard_fork_2 in [false, true] {
            let operators: Vec<_> = operators(hard_fork_2).collect();

            for (atom, name) in &operators {
                assert_eq!(operator_atom_for(name, hard_fork_2), Some(*atom));
                assert_eq!(operator_name_for(atom, hard_fork_2), Some(*name));
            }

            assert_eq!(
                operators.len(),
                OPERATORS.len() + PRE_HARD_FORK_2_OPERATORS.len()
            );
        }
    }

    #[test]
    fn secp_keywords_follow_the_target() {
        assert_eq!(
            operator_atom_for("secp256k1_verify", false),
            Some(&[0x13, 0xd6, 0x1f, 0x00][..])
        );
        assert_eq!(
            operator_atom_for("secp256k1_verify", true),
            Some(&[0x40][..])
        );
        assert_eq!(
            operator_atom_for("secp256r1_verify", true),
            Some(&[0x41][..])
        );
        assert_eq!(operator_name_for(&[0x40], false), None);
        assert_eq!(operator_name_for(&[0x40], true), Some("secp256k1_verify"));
        assert_eq!(operator_name_for(&[0x13, 0xd6, 0x1f, 0x00], true), None);
        assert_eq!(operator_name_for(&[0x3f], false), Some("sha256tree"));
    }
}
