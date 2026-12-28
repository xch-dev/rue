# Wycheproof vectors for P-384

The ECDSA test vectors for P-384 (secp384r1) of [Project Wycheproof](https://github.com/C2SP/wycheproof),
copied from `testvectors_v1` at revision `c0cfeee0654850a5f407628a00381e6e685227cd` without
changes, under the Apache-2.0 license in `LICENSE`. `tests/p384.rs` runs `std::p384::p384_verify`
against every one of them.

| File | Hash | Signature encoding |
| --- | --- | --- |
| `ecdsa_secp384r1_sha256_test.json` | SHA-256 | DER |
| `ecdsa_secp384r1_sha384_p1363_test.json` | SHA-384 | r and s, 48 bytes each (IEEE P1363) |
| `ecdsa_secp384r1_sha512_p1363_test.json` | SHA-512, cut to its first 48 bytes | r and s, 48 bytes each (IEEE P1363) |
