//! The documentation of the builtins, which are declared in Rust rather than in Rue, so they can't
//! have `///` comments. The language server shows it the same way as the documentation of
//! declarations in Rue.

/// The documentation of the builtin type with the name.
pub fn builtin_type_documentation(name: &str) -> Option<&'static str> {
    Some(match name {
        "Atom" => {
            "Any atom: a string of bytes, which can also be read as an integer, a string, a key \
             or a signature. Every type of atom is assignable to it."
        }
        "Bytes" => {
            "Bytes of any length. Strings, `Bytes32` and `nil` are assignable to it, and other \
             atoms, such as `Int` and `PublicKey`, need a cast."
        }
        "Bytes32" => "Exactly 32 bytes, such as a hash, coin ID or puzzle hash.",
        "String" => "A UTF-8 string, written in quotes.",
        "PublicKey" => "A 48 byte BLS public key, a point on the G1 curve.",
        "Signature" => "A 96 byte BLS signature, a point on the G2 curve.",
        "K1PublicKey" => {
            "A 33 byte compressed secp256k1 public key, which `secp256k1_verify` checks signatures \
             against."
        }
        "K1Signature" => "A 64 byte secp256k1 signature, which `secp256k1_verify` checks.",
        "R1PublicKey" => {
            "A 33 byte compressed secp256r1 public key, which `secp256r1_verify` checks signatures \
             against."
        }
        "R1Signature" => "A 64 byte secp256r1 signature, which `secp256r1_verify` checks.",
        "Int" => {
            "A signed integer of any size, stored as a big-endian two's complement atom. \
             Arithmetic produces it with no unneeded leading bytes, but an `Int` from a solution \
             isn't checked for them."
        }
        "Bool" => "`true` or `false`, which are the atoms `1` and `nil`.",
        "Any" => {
            "Any value: an atom or a pair. Every value is assignable to it, and `is` narrows it \
             to a more specific type."
        }
        "Never" => {
            "The type of an expression that never produces a value, such as `raise`. It's \
             assignable to every type."
        }
        "List" => {
            "A list of items of type `T`: either `nil`, or a pair of an item and the rest of the \
             list."
        }
        "AlternatingList" => {
            "A list whose items alternate between type `A` and type `B`, starting with `A`, such \
             as the public keys and messages that `bls_verify` takes."
        }
        _ => return None,
    })
}

/// The documentation of the builtin function or constant with the name.
pub fn builtin_symbol_documentation(name: &str) -> Option<&'static str> {
    Some(match name {
        "unchecked_cast" => {
            "Treats a value as being of type `T` without checking it. Nothing is compiled for \
             it, so the value isn't changed or checked at runtime. Prefer narrowing with `is`, \
             which checks the value."
        }
        "sha256" => {
            "The SHA-256 hash of the bytes, or of several values joined together. It's computed \
             when the program runs, even for a constant; `sha256_inline` computes it when \
             compiling instead."
        }
        "sha256_inline" => {
            "The SHA-256 hash of the bytes. If they're known when compiling, the hash is computed \
             then and the program holds the 32 byte result, which costs less to run, and only \
             takes more bytes than `sha256` when the value is a few bytes shorter than the hash."
        }
        "keccak256" => {
            "The Keccak-256 hash of the bytes, or of several values joined together, as used by \
             Ethereum. Only available after hard fork 2 (the `hard_fork_2` option); \
             `keccak256_verify` works before it."
        }
        "keccak256_inline" => {
            "The Keccak-256 hash of the bytes, computed when compiling if they're known then, \
             like `sha256_inline`. Only available after hard fork 2 (the `hard_fork_2` option)."
        }
        "sha256tree" => {
            "The tree hash of the value, the same as `tree_hash` from the standard library, \
             computed by a single operator, which costs less to run. Only available after hard \
             fork 2 (the `hard_fork_2` option)."
        }
        "concat" => "The bytes of each value in the list, joined together.",
        "coinid" => {
            "The ID of a coin, which is the SHA-256 hash of its parent coin ID, its puzzle hash \
             and its amount. It raises an error if the parent coin ID or the puzzle hash isn't 32 \
             bytes, or if the amount is negative, has an unneeded leading zero byte or is more \
             than 2^64 - 1."
        }
        "sum" => "The sum of the integers in the list, or `0` if it's empty.",
        "difference" => {
            "The first integer in the list minus each of the others, or `0` if it's empty."
        }
        "product" => "The product of the integers in the list, or `1` if it's empty.",
        "divmod" => {
            "The quotient and remainder of dividing the numerator by the denominator, rounding \
             the quotient down (toward negative infinity), as a pair. It raises an error if the \
             denominator is `0`."
        }
        "modpow" => {
            "The base raised to the power of the exponent, modulo the modulus. Only available \
             after hard fork 2 (the `hard_fork_2` option)."
        }
        "any" => "Whether any of the booleans in the list is `true`.",
        "all" => "Whether all of the booleans in the list are `true`.",
        "pubkey_for_exp" => {
            "The BLS public key for a secret key: the G1 generator multiplied by the exponent, \
             which is read as a signed integer and reduced modulo the group order."
        }
        "g1_sum" => "The sum of the G1 points (public keys) in the list.",
        "g1_difference" => "The first G1 point (public key) in the list minus each of the others.",
        "g2_sum" => "The sum of the G2 points (signatures) in the list.",
        "g2_difference" => "The first G2 point (signature) in the list minus each of the others.",
        "g1_map" => {
            "Hashes the data to a G1 point, with the domain separation tag `dst` if it's given, \
             or `BLS_SIG_BLS12381G1_XMD:SHA-256_SSWU_RO_AUG_` if it isn't."
        }
        "g2_map" => {
            "Hashes the data to a G2 point, with the domain separation tag `dst` if it's given, \
             or `BLS_SIG_BLS12381G2_XMD:SHA-256_SSWU_RO_AUG_` if it isn't."
        }
        "bls_pairing_identity" => {
            "Checks that the product of the pairings of each G1 point with the G2 point after it \
             is the identity, and raises an error if it isn't."
        }
        "bls_verify" => {
            "Checks that the signature is a valid aggregate BLS signature of each message by the \
             public key before it, and raises an error if it isn't."
        }
        "secp256k1_verify" => {
            "Checks that the signature is a valid secp256k1 signature of the message hash by the \
             public key, and raises an error if it isn't."
        }
        "secp256r1_verify" => {
            "Checks that the signature is a valid secp256r1 signature of the message hash by the \
             public key, and raises an error if it isn't."
        }
        "keccak256_verify" => {
            "Checks that the Keccak-256 hash of the value is the hash, and raises an error if it \
             isn't. It works before hard fork 2, where `keccak256` isn't available; after it, \
             `assert keccak256(value) == hash` is the same."
        }
        "INFINITY_G1" => {
            "The point at infinity on the G1 curve: the identity for adding public keys."
        }
        "INFINITY_G2" => {
            "The point at infinity on the G2 curve: the identity for adding signatures, and the \
             aggregate signature of no messages."
        }
        _ => return None,
    })
}
