//! Tests of `std::p384::p384_verify`, the ECDSA verifier for P-384 in the standard library.
//!
//! The verifier is compiled with `operand_limits` and run with the flags of mainnet's mempool
//! today, against an independent implementation of the curve here, signatures made here, the
//! special cases of its point arithmetic, malformed inputs, and every ECDSA vector of Project
//! Wycheproof for P-384 (see `p384/wycheproof/README.md`).

// The names of the variables are those of the formulas.
#![allow(clippy::many_single_char_names)]

use std::{
    collections::BTreeMap,
    fs,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    sync::{
        LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
    thread,
};

use clvmr::{
    Allocator, ChiaDialect, NodePtr, run_program,
    serde::{node_from_bytes, node_to_bytes},
};
use num_bigint::BigInt;
use num_traits::{One, Signed, Zero};
use rue_compiler::{Compiler, FileTree, normalize_path};
use rue_lir::{COST_PER_BYTE, ClvmTarget};
use rue_options::CompilerOptions;
use serde_json::Value;
use sha2::{Digest, Sha256, Sha384, Sha512};

// An implementation of the curve in affine coordinates, with inverses, as SEC 2 defines it, to
// check the verifier against and to make signatures and hints with.

struct Curve {
    p: BigInt,
    n: BigInt,
    b: BigInt,
    g: (BigInt, BigInt),
}

fn int(hex: &str) -> BigInt {
    BigInt::parse_bytes(hex.as_bytes(), 16).unwrap()
}

fn pow2(exponent: u32) -> BigInt {
    BigInt::one() << exponent
}

static CURVE: LazyLock<Curve> = LazyLock::new(|| Curve {
    p: pow2(384) - pow2(128) - pow2(96) + pow2(32) - 1,
    n: int(
        "ffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973",
    ),
    b: int(
        "b3312fa7e23ee7e4988e056be3f82d19181d9c6efe8141120314088f5013875ac656398d8a2ed19d2a85c8edd3ec2aef",
    ),
    g: (
        int(
            "aa87ca22be8b05378eb1c71ef320ad746e1d3b628ba79b9859f741e082542a385502f25dbf55296c3a545e3872760ab7",
        ),
        int(
            "3617de4a96262c6f5d9e98bf9292dc29f8f41dbd289a147ce9da3113b5f0b8c00a60b1ce1d7e819d7a431d7c90ea0e5f",
        ),
    ),
});

fn p() -> &'static BigInt {
    &CURVE.p
}

fn n() -> &'static BigInt {
    &CURVE.n
}

/// The generator.
static G: LazyLock<Affine> = LazyLock::new(|| Some(CURVE.g.clone()));

/// A point, or `None` for the point at infinity.
type Affine = Option<(BigInt, BigInt)>;

/// `x` modulo `m`, from 0 to m - 1.
fn modulo(x: &BigInt, m: &BigInt) -> BigInt {
    ((x % m) + m) % m
}

fn inverse(x: &BigInt, m: &BigInt) -> BigInt {
    modulo(x, m).modinv(m).unwrap()
}

fn is_on_curve(point: &Affine) -> bool {
    let Some((x, y)) = point else {
        return true;
    };
    !x.is_negative()
        && x < p()
        && !y.is_negative()
        && y < p()
        && modulo(&(y * y - x * x * x + 3 * x - &CURVE.b), p()).is_zero()
}

fn add(a: &Affine, b: &Affine) -> Affine {
    let (Some((x1, y1)), Some((x2, y2))) = (a, b) else {
        return a.clone().or_else(|| b.clone());
    };
    let slope = if x1 == x2 {
        if modulo(&(y1 + y2), p()).is_zero() {
            return None;
        }
        (3 * x1 * x1 - 3) * inverse(&(2 * y1), p())
    } else {
        (y2 - y1) * inverse(&(x2 - x1), p())
    };
    let x = modulo(&(&slope * &slope - x1 - x2), p());
    let y = modulo(&(slope * (x1 - &x) - y1), p());
    Some((x, y))
}

/// A point in homogeneous projective coordinates, (x / z, y / z), with a z of zero for the point
/// at infinity. Only `multiply` uses them, to take one inverse rather than one for each step.
type Projective = (BigInt, BigInt, BigInt);

fn projective_add(a: &Projective, b: &Projective) -> Projective {
    let p = p();
    let ((x1, y1, z1), (x2, y2, z2)) = (a, b);
    if z1.is_zero() {
        return b.clone();
    }
    if z2.is_zero() {
        return a.clone();
    }
    let u = modulo(&(y2 * z1 - y1 * z2), p);
    let v = modulo(&(x2 * z1 - x1 * z2), p);
    if v.is_zero() {
        if !u.is_zero() {
            return (BigInt::zero(), BigInt::one(), BigInt::zero());
        }
        // The same point, so the tangent: a slope of (3x^2 - 3) / 2y.
        if y1.is_zero() {
            return (BigInt::zero(), BigInt::one(), BigInt::zero());
        }
        let w = 3 * (x1 * x1 - z1 * z1);
        let s = y1 * z1;
        let b = x1 * y1 * &s;
        let h = modulo(&(&w * &w - 8 * &b), p);
        let x = modulo(&(2 * &h * &s), p);
        let y = modulo(&(w * (4 * b - h) - 8 * y1 * y1 * &s * &s), p);
        let z = modulo(&(8 * &s * &s * &s), p);
        return (x, y, z);
    }
    let vv = &v * &v;
    let vvv = &vv * &v;
    let zz = z1 * z2;
    let w = modulo(&(&u * &u * &zz - &vvv - 2 * &vv * x1 * z2), p);
    let x = modulo(&(&v * &w), p);
    let y = modulo(&(u * (vv * x1 * z2 - w) - &vvv * y1 * z2), p);
    let z = modulo(&(vvv * zz), p);
    (x, y, z)
}

fn multiply(k: &BigInt, point: &Affine) -> Affine {
    let k = modulo(k, n());
    let Some((x, y)) = point else {
        return None;
    };
    let base = (x.clone(), y.clone(), BigInt::one());
    let mut result = (BigInt::zero(), BigInt::one(), BigInt::zero());
    for bit in (0..k.bits()).rev() {
        result = projective_add(&result, &result);
        if k.bit(bit) {
            result = projective_add(&result, &base);
        }
    }
    let (x, y, z) = result;
    if z.is_zero() {
        return None;
    }
    let inverse = inverse(&z, p());
    Some((modulo(&(x * &inverse), p()), modulo(&(y * inverse), p())))
}

/// H = 2^192 G.
static H: LazyLock<(BigInt, BigInt)> = LazyLock::new(|| multiply(&pow2(192), &G).unwrap());

fn negate(point: &Affine) -> Affine {
    point.as_ref().map(|(x, y)| (x.clone(), modulo(&-y, p())))
}

fn square_root(value: &BigInt) -> Option<BigInt> {
    // P is 3 modulo 4.
    let root = modulo(value, p()).modpow(&((p() + 1) >> 2), p());
    (modulo(&(&root * &root - value), p()))
        .is_zero()
        .then_some(root)
}

/// The y coordinates of the points with the x coordinate `x`, if there are any.
fn ys(x: &BigInt) -> Option<(BigInt, BigInt)> {
    let y = square_root(&(x * x * x - 3 * x + &CURVE.b))?;
    let other = p() - &y;
    Some((y, other))
}

fn hash_int(hash: &[u8]) -> BigInt {
    BigInt::from_bytes_be(num_bigint::Sign::Plus, hash)
}

/// A number from 1 to N - 1 that follows from the label.
fn scalar(label: &str) -> BigInt {
    let k = modulo(&hash_int(&Sha512::digest(label.as_bytes())), n());
    if k.is_zero() { BigInt::one() } else { k }
}

struct Key {
    secret: BigInt,
    point: (BigInt, BigInt),
}

impl Key {
    fn new(secret: BigInt) -> Self {
        let point = multiply(&secret, &G).unwrap();
        Self { secret, point }
    }

    fn sign(&self, hash: &[u8], nonce: &BigInt) -> (BigInt, BigInt) {
        let r = modulo(&multiply(nonce, &G).unwrap().0, n());
        let s = modulo(
            &(inverse(nonce, n()) * (hash_int(hash) + &r * &self.secret)),
            n(),
        );
        assert!(!r.is_zero() && !s.is_zero());
        (r, s)
    }
}

/// Whether r and s are both from 1 to N - 1, as ECDSA requires.
fn in_range(r: &BigInt, s: &BigInt) -> bool {
    r.is_positive() && r < n() && s.is_positive() && s < n()
}

/// The point R = (e / s) G + (r / s) Q of a signature, if the signature is valid.
fn signature_point(
    q: &(BigInt, BigInt),
    hash: &[u8],
    r: &BigInt,
    s: &BigInt,
) -> Option<(BigInt, BigInt)> {
    if !in_range(r, s) {
        return None;
    }
    let w = inverse(s, n());
    let point = add(
        &multiply(&(hash_int(hash) * &w), &G),
        &multiply(&(r * &w), &Some(q.clone())),
    )?;
    (&modulo(&point.0, n()) == r).then_some(point)
}

/// A multiplier for which t * r and t * s are both about 192 bits long, modulo N, in absolute
/// value. The remainders of Euclid's algorithm for N and r / s are multiples of r / s by
/// coefficients that grow as the remainders shrink, so it's stopped half way.
fn short_multiplier(r: &BigInt, s: &BigInt) -> BigInt {
    let ratio = modulo(&(r * inverse(s, n())), n());
    let (mut remainder, mut next_remainder) = (n().clone(), ratio);
    let (mut coefficient, mut next_coefficient) = (BigInt::zero(), BigInt::one());
    while next_remainder >= pow2(192) {
        let quotient = &remainder / &next_remainder;
        let new_remainder = &remainder - &quotient * &next_remainder;
        remainder = std::mem::replace(&mut next_remainder, new_remainder);
        let new_coefficient = &coefficient - &quotient * &next_coefficient;
        coefficient = std::mem::replace(&mut next_coefficient, new_coefficient);
    }
    // next_remainder = next_coefficient * r / s, so t * s = next_coefficient and t * r =
    // next_remainder.
    modulo(&(next_coefficient * inverse(s, n())), n())
}

// The verifier's inputs.

/// The arguments of `p384_verify`, which can be anything, to test what it does with bad ones.
#[derive(Clone)]
struct Inputs {
    key: (BigInt, BigInt),
    hash: Vec<u8>,
    r: BigInt,
    s: BigInt,
    multiplier: BigInt,
    y: BigInt,
    x_is_r_plus_n: bool,
}

impl Inputs {
    /// The inputs for a valid signature, with the hint the spender would give, or `None` if the
    /// signature isn't valid.
    fn complete(
        q: &(BigInt, BigInt),
        hash: &[u8],
        r: &BigInt,
        s: &BigInt,
        multiplier: Option<BigInt>,
    ) -> Option<Self> {
        let point = signature_point(q, hash, r, s)?;
        Some(Self {
            key: q.clone(),
            hash: hash.to_vec(),
            r: r.clone(),
            s: s.clone(),
            multiplier: multiplier.unwrap_or_else(|| short_multiplier(r, s)),
            x_is_r_plus_n: &point.0 != r,
            y: point.1,
        })
    }

    /// What someone with a signature that isn't valid could give: for each x that R could have,
    /// the points of the curve with that x, if there are any (and otherwise two numbers that
    /// aren't), so that only the equation is left to refuse it. With the short multiplier, if
    /// there is one, and with others.
    fn attempts(q: &(BigInt, BigInt), hash: &[u8], r: &BigInt, s: &BigInt) -> Vec<Self> {
        let mut multipliers = vec![BigInt::one(), pow2(383)];
        if in_range(r, s) {
            multipliers.push(short_multiplier(r, s));
        }
        Self::attempts_with(q, hash, r, s, &multipliers)
    }

    /// `attempts` with only the short multiplier, if there is one, and otherwise 1, which is
    /// enough for vectors that are checked by the thousand.
    fn few_attempts(q: &(BigInt, BigInt), hash: &[u8], r: &BigInt, s: &BigInt) -> Vec<Self> {
        let multiplier = if in_range(r, s) {
            short_multiplier(r, s)
        } else {
            BigInt::one()
        };
        Self::attempts_with(q, hash, r, s, &[multiplier])
    }

    fn attempts_with(
        q: &(BigInt, BigInt),
        hash: &[u8],
        r: &BigInt,
        s: &BigInt,
        multipliers: &[BigInt],
    ) -> Vec<Self> {
        let mut attempts = Vec::new();
        for (x_is_r_plus_n, x) in [(false, r.clone()), (true, r + n())] {
            let (y1, y2) = ys(&x).unwrap_or((BigInt::one(), BigInt::from(2)));
            for y in [y1, y2] {
                for multiplier in multipliers {
                    attempts.push(Self {
                        key: q.clone(),
                        hash: hash.to_vec(),
                        r: r.clone(),
                        s: s.clone(),
                        multiplier: multiplier.clone(),
                        y: y.clone(),
                        x_is_r_plus_n,
                    });
                }
            }
        }
        attempts
    }

    fn solution(&self, allocator: &mut Allocator) -> NodePtr {
        let r = allocator.new_number(self.r.clone()).unwrap();
        self.solution_with_r(allocator, r)
    }

    /// The solution, with r given as an atom, which can be one that isn't canonical.
    fn solution_with_r(&self, allocator: &mut Allocator, r: NodePtr) -> NodePtr {
        let list = |items: &[NodePtr], allocator: &mut Allocator| {
            let mut list = allocator.nil();
            for item in items.iter().rev() {
                list = allocator.new_pair(*item, list).unwrap();
            }
            list
        };
        let numbers = [&self.key.0, &self.key.1, &self.s, &self.multiplier, &self.y]
            .map(|number| allocator.new_number(number.clone()).unwrap());
        let [key_x, key_y, s, multiplier, y] = numbers;
        let flag = if self.x_is_r_plus_n {
            allocator.one()
        } else {
            allocator.nil()
        };
        let key = list(&[key_x, key_y], allocator);
        let hash = allocator.new_atom(&self.hash).unwrap();
        let signature = list(&[r, s], allocator);
        let hint = list(&[multiplier, y, flag], allocator);
        list(&[key, hash, signature, hint], allocator)
    }
}

// The verifier.

const MAX_COST: u64 = 11_000_000_000;

const TARGET: ClvmTarget = ClvmTarget {
    operand_limits: true,
    hard_fork_2: false,
};

fn test_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/p384")
}

/// `p384/verify.rue`, compiled for mainnet today with its operand limits.
static PROGRAM: LazyLock<Vec<u8>> = LazyLock::new(|| {
    let path = test_dir().join("verify.rue");
    let base_path = test_dir().canonicalize().unwrap();
    let mut ctx = Compiler::new(CompilerOptions {
        operand_limits: true,
        ..CompilerOptions::default()
    });
    let tree = FileTree::compile_file(&mut ctx, &path).unwrap();
    let diagnostics = ctx
        .take_diagnostics()
        .iter()
        .map(|diagnostic| diagnostic.full_message(&base_path))
        .collect::<Vec<_>>();
    assert!(diagnostics.is_empty(), "{diagnostics:#?}");
    let mut allocator = Allocator::new();
    let kind = normalize_path(&path).unwrap();
    let program = tree
        .main(&mut ctx, &mut allocator, &kind, base_path)
        .unwrap()
        .unwrap();
    node_to_bytes(&allocator, program).unwrap()
});

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Outcome {
    Accepted,
    Rejected,
    Raised,
}

/// Runs the verifier, and returns what it said and the cost of running it.
fn run(inputs: &Inputs) -> (Outcome, u64) {
    run_solution(|allocator| inputs.solution(allocator))
}

/// Runs the verifier with the solution that `solution` makes.
fn run_solution(solution: impl FnOnce(&mut Allocator) -> NodePtr) -> (Outcome, u64) {
    let mut allocator = Allocator::new();
    let program = node_from_bytes(&mut allocator, &PROGRAM).unwrap();
    let solution = solution(&mut allocator);
    match run_program(
        &mut allocator,
        &ChiaDialect::new(TARGET.flags()),
        program,
        solution,
        MAX_COST,
    ) {
        Ok(reduction) => {
            let outcome = match allocator.atom(reduction.1).as_ref() {
                [1] => Outcome::Accepted,
                [] => Outcome::Rejected,
                other => panic!("verify returned {other:?}"),
            };
            (outcome, reduction.0)
        }
        Err(_) => (Outcome::Raised, 0),
    }
}

fn accepts(inputs: &Inputs) -> bool {
    let (outcome, _) = run(inputs);
    // The verifier returns false for anything it doesn't accept, rather than raising.
    assert_ne!(outcome, Outcome::Raised);
    outcome == Outcome::Accepted
}

/// Checks that the verifier accepts each input that's expected to be accepted, and refuses the
/// others, in parallel, since each run takes a while.
fn check_all(jobs: &[(String, Inputs, bool)]) {
    let threads = thread::available_parallelism().map_or(1, NonZeroUsize::get);
    let next = AtomicUsize::new(0);
    thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                while let Some((id, inputs, expected)) =
                    jobs.get(next.fetch_add(1, Ordering::Relaxed))
                {
                    assert_eq!(accepts(inputs), *expected, "{id}");
                }
            });
        }
    });
}

fn test_key() -> Key {
    Key::new(scalar("p384 test key"))
}

fn sha256(data: &[u8]) -> Vec<u8> {
    Sha256::digest(data).to_vec()
}

fn valid(key: &Key, label: &str) -> Inputs {
    let hash = sha256(label.as_bytes());
    let (r, s) = key.sign(&hash, &scalar(&format!("nonce {label}")));
    Inputs::complete(&key.point, &hash, &r, &s, None).unwrap()
}

// The constants

/// The constants of `p384.rue`, by name.
fn source_constants() -> BTreeMap<String, BigInt> {
    let source = include_str!("../../rue-compiler/src/std/p384.rue");
    let mut constants = BTreeMap::new();
    // The name of the `Point` constant whose fields are being read.
    let mut point = None;
    for line in source.lines() {
        let line = line.strip_prefix("export ").unwrap_or(line);
        if let Some(rest) = line.strip_prefix("const ") {
            if let Some((name, value)) = rest.split_once(": Int = 0x") {
                let hex = value.strip_suffix(" as Int;").unwrap();
                constants.insert(name.to_string(), int(hex));
            } else if let Some(name) = rest.strip_suffix(": Point = Point {") {
                point = Some(name.split(':').next().unwrap().to_string());
            }
        } else if let Some(name) = &point {
            if line == "};" {
                point = None;
            } else {
                let (field, value) = line.trim().split_once(": 0x").unwrap();
                let hex = value.strip_suffix(" as Int,").unwrap();
                constants.insert(format!("{name}.{field}"), int(hex));
            }
        }
    }
    constants
}

#[test]
fn constants() {
    let constants = source_constants();
    let h = H.clone();
    let expected = BTreeMap::from([
        ("P".to_string(), p().clone()),
        ("N".to_string(), n().clone()),
        ("B".to_string(), CURVE.b.clone()),
        ("G.x".to_string(), CURVE.g.0.clone()),
        ("G.y".to_string(), CURVE.g.1.clone()),
        ("H.x".to_string(), h.0),
        ("H.y".to_string(), h.1),
        ("TWO_192".to_string(), pow2(192)),
    ]);
    assert_eq!(constants, expected);

    // The exported names are the same values as P and N.
    let source = include_str!("../../rue-compiler/src/std/p384.rue");
    assert!(source.contains("export const P384_PRIME: Int = P;"));
    assert!(source.contains("export const P384_ORDER: Int = N;"));

    // G is a point of the curve of order N.
    assert!(is_on_curve(&G));
    assert_eq!(multiply(&(n() - 1), &G), negate(&G));
    assert_eq!(add(&multiply(&(n() - 1), &G), &G), None);
}

// Signatures made here

#[test]
fn valid_signatures() {
    let key = test_key();
    let other = Key::new(scalar("another key"));
    for index in 0..8 {
        let label = format!("message {index}");
        let inputs = valid(&key, &label);
        assert!(accepts(&inputs));

        // The other s is as valid for ECDSA, and here.
        let mut negated = Inputs::complete(
            &key.point,
            &inputs.hash,
            &inputs.r,
            &(n() - &inputs.s),
            None,
        )
        .unwrap();
        assert!(accepts(&negated));

        // Any multiplier but zero gives the same answer.
        for multiplier in [
            BigInt::one(),
            BigInt::from(2),
            n() - 1,
            pow2(383),
            inputs.s.clone(),
        ] {
            negated.multiplier = multiplier.clone();
            assert!(accepts(&negated));
            let mut inputs = inputs.clone();
            inputs.multiplier = multiplier;
            assert!(accepts(&inputs));
        }

        // Not for another hash, or another key, whatever the hint.
        let another = sha256(format!("another {index}").as_bytes());
        let mut changed = inputs.clone();
        changed.hash.clone_from(&another);
        assert!(!accepts(&changed));
        for attempt in Inputs::attempts(&key.point, &another, &inputs.r, &inputs.s) {
            assert!(!accepts(&attempt));
        }
        let mut changed = inputs.clone();
        changed.key.clone_from(&other.point);
        assert!(!accepts(&changed));
        for attempt in Inputs::attempts(&other.point, &inputs.hash, &inputs.r, &inputs.s) {
            assert!(!accepts(&attempt));
        }
    }
}

#[test]
fn every_bit_matters() {
    let key = test_key();
    let inputs = valid(&key, "bits");
    let flip = |value: &BigInt, bit: u64| value ^ (BigInt::one() << bit);
    for bit in (0..384).step_by(7) {
        let mut changed = inputs.clone();
        changed.r = flip(&inputs.r, bit);
        assert!(!accepts(&changed));
        let mut changed = inputs.clone();
        changed.s = flip(&inputs.s, bit);
        assert!(!accepts(&changed));
        let mut changed = inputs.clone();
        changed.y = flip(&inputs.y, bit);
        assert!(!accepts(&changed));
        let mut changed = inputs.clone();
        changed.key.0 = flip(&inputs.key.0, bit);
        assert!(!accepts(&changed));
        let mut changed = inputs.clone();
        changed.key.1 = flip(&inputs.key.1, bit);
        assert!(!accepts(&changed));
    }
    for bit in (0..256).step_by(5) {
        let mut changed = inputs.clone();
        changed.hash[bit / 8] ^= 1 << (bit % 8);
        assert!(!accepts(&changed));
    }
    let mut changed = inputs.clone();
    changed.x_is_r_plus_n = true;
    assert!(!accepts(&changed));
}

// The checks of the inputs

#[test]
fn scalars_are_from_1_to_n_minus_1() {
    let key = test_key();
    let inputs = valid(&key, "scalars");
    let big = pow2(384);
    let huge = pow2(4000);
    let out_of_range = [
        BigInt::zero(),
        n().clone(),
        n() + 1,
        &big - 1,
        BigInt::from(-1),
        -n() + 1,
        huge.clone(),
        -huge,
    ];
    for bad in &out_of_range {
        let mut changed = inputs.clone();
        changed.r.clone_from(bad);
        assert!(!accepts(&changed));
        for attempt in Inputs::attempts(&key.point, &inputs.hash, bad, &inputs.s) {
            assert!(!accepts(&attempt));
        }
        let mut changed = inputs.clone();
        changed.s.clone_from(bad);
        assert!(!accepts(&changed));
        for attempt in Inputs::attempts(&key.point, &inputs.hash, &inputs.r, bad) {
            assert!(!accepts(&attempt));
        }
        let mut changed = inputs.clone();
        changed.multiplier.clone_from(bad);
        assert!(!accepts(&changed));
    }
    // r - N is negative, though with the flag the x of R would be r, as it is.
    let mut changed = inputs.clone();
    changed.r = &inputs.r - n();
    changed.x_is_r_plus_n = true;
    assert!(!accepts(&changed));

    // The same numbers modulo N are refused too.
    let mut changed = inputs.clone();
    changed.multiplier = &inputs.multiplier + n();
    assert!(!accepts(&changed));
    let mut changed = inputs.clone();
    changed.r = &inputs.r + n();
    assert!(!accepts(&changed));
    let mut changed = inputs.clone();
    changed.s = &inputs.s - n();
    assert!(!accepts(&changed));

    // With a multiplier of zero, every scalar would be zero, and the sum the point at infinity.
    // It's refused for any signature.
    for (r, s) in [
        (inputs.r.clone(), inputs.s.clone()),
        (BigInt::one(), BigInt::one()),
    ] {
        for y in [inputs.y.clone(), p() - &inputs.y, BigInt::zero()] {
            let mut changed = inputs.clone();
            changed.r.clone_from(&r);
            changed.s.clone_from(&s);
            changed.y = y;
            changed.multiplier = BigInt::zero();
            assert!(!accepts(&changed));
        }
    }
}

#[test]
fn atoms_longer_than_256_bytes_raise() {
    // A number with leading zeros is the same number, but mainnet limits the length of an operand
    // of `*` to 256 bytes until hard fork 2, so a long one raises rather than being refused.
    let key = test_key();
    let inputs = valid(&key, "padded");
    let solution = |padding: usize| {
        let inputs = &inputs;
        move |allocator: &mut Allocator| {
            let mut atom = vec![0; padding];
            let canonical = allocator.new_number(inputs.r.clone()).unwrap();
            atom.extend(allocator.atom(canonical).as_ref());
            let r = allocator.new_atom(&atom).unwrap();
            inputs.solution_with_r(allocator, r)
        }
    };
    assert_eq!(run_solution(solution(0)).0, Outcome::Accepted);
    assert_eq!(run_solution(solution(10)).0, Outcome::Accepted);
    assert_eq!(run_solution(solution(300)).0, Outcome::Raised);
}

#[test]
fn the_point_r_is_checked() {
    let key = test_key();
    let inputs = valid(&key, "r point");
    // The other point with the same x, a y that isn't on the curve, and ones that aren't reduced.
    for y in [
        p() - &inputs.y,
        &inputs.y + 1,
        BigInt::zero(),
        p().clone(),
        &inputs.y + p(),
        &inputs.y - p(),
        pow2(4000),
    ] {
        let mut changed = inputs.clone();
        changed.y = y;
        assert!(!accepts(&changed));
    }
}

#[test]
fn the_public_key_is_a_point_of_the_curve() {
    let key = test_key();
    let inputs = valid(&key, "public key");
    let (x, y) = key.point.clone();
    for bad in [
        (x.clone(), p() - &y),
        (x.clone(), &y + 1),
        (&x + 1, y.clone()),
        (y.clone(), x.clone()),
        (BigInt::zero(), BigInt::zero()),
        (x.clone(), BigInt::zero()),
        (p().clone(), y.clone()),
        (x.clone(), p().clone()),
        (&x - p(), y.clone()),
        (x.clone(), &y - p()),
        (&x + p(), y.clone()),
        (x.clone(), &y + p()),
        (pow2(4000), y.clone()),
    ] {
        let mut changed = inputs.clone();
        changed.key = bad.clone();
        assert!(!accepts(&changed));
        for attempt in Inputs::attempts(&bad, &inputs.hash, &inputs.r, &inputs.s) {
            assert!(!accepts(&attempt));
        }
    }
}

/// A hash and a signature of it that's valid for the public key `q`, made without its secret key:
/// R = uG + vQ is chosen first, and the hash follows from it. It's a way to reach a chosen key or
/// a chosen R, and not a forgery, since the hash isn't of a message.
fn forged(q: &(BigInt, BigInt), u: &BigInt, v: &BigInt) -> (Vec<u8>, BigInt, BigInt) {
    let point = add(&multiply(u, &G), &multiply(v, &Some(q.clone()))).unwrap();
    let r = modulo(&point.0, n());
    let s = modulo(&(&r * inverse(v, n())), n());
    let (_, hash) = modulo(&(u * &s), n()).to_bytes_be();
    let mut padded = vec![0; 48 - hash.len()];
    padded.extend(hash);
    (padded, r, s)
}

#[test]
fn hashes_of_up_to_48_bytes() {
    let key = test_key();
    let (hash, r, s) = forged(&key.point, &BigInt::from(5), &BigInt::from(7));
    assert!(accepts(
        &Inputs::complete(&key.point, &hash, &r, &s, None).unwrap()
    ));

    // The hash is a number, so leading zero bytes don't change it, but a hash of 49 bytes is
    // refused even when it's the same number.
    let mut padded = vec![0];
    padded.extend(&hash);
    let mut inputs = Inputs::complete(&key.point, &hash, &r, &s, None).unwrap();
    inputs.hash = padded;
    assert!(!accepts(&inputs));

    // Shorter hashes, down to none at all.
    for length in [0, 1, 20, 31, 32, 33, 47] {
        let short = hash[48 - length..].to_vec();
        let mut zeroed = vec![0; 48 - length];
        zeroed.extend(&short);
        let (r, s) = key.sign(&zeroed, &scalar(&format!("short {length}")));
        let inputs = Inputs::complete(&key.point, &short, &r, &s, None).unwrap();
        assert!(accepts(&inputs));
        let mut padded = inputs.clone();
        padded.hash = zeroed;
        assert!(accepts(&padded));
    }
}

#[test]
fn a_key_with_a_coordinate_that_is_not_reduced() {
    // A point whose x is small enough for x + P to be below 2^384: the key is accepted with x and
    // refused with x + P, which is the same number modulo P.
    let (x, y) = (1..100)
        .map(BigInt::from)
        .find_map(|x| ys(&x).map(|(y, _)| (x, y)))
        .unwrap();
    let q = (x.clone(), y.clone());
    let (hash, r, s) = forged(&q, &BigInt::from(11), &BigInt::from(13));
    let inputs = Inputs::complete(&q, &hash, &r, &s, None).unwrap();
    assert!(accepts(&inputs));
    let mut changed = inputs.clone();
    changed.key = (x + p(), y);
    assert!(!accepts(&changed));
}

#[test]
fn the_x_of_r_can_be_r_plus_n() {
    // ECDSA compares r with the x of R modulo N, and P is larger than N, so r can stand for r + N.
    // It happens once in 2^194 signatures, so one is made here from its R, for the key that
    // follows from it.
    let (x, y) = (1..100)
        .map(|offset| n() + offset)
        .find_map(|x| ys(&x).map(|(y, _)| (x, y)))
        .unwrap();
    assert!(&x < p());
    let (u, v) = (BigInt::from(3), BigInt::from(5));
    // R = uG + vQ, for Q = (R - uG) / v.
    let r_point = Some((x.clone(), y.clone()));
    let q = multiply(
        &inverse(&v, n()),
        &add(&r_point, &negate(&multiply(&u, &G))),
    )
    .unwrap();
    let (hash, r, s) = forged(&q, &u, &v);
    assert_eq!(r, &x - n());

    let inputs = Inputs::complete(&q, &hash, &r, &s, None).unwrap();
    assert!(inputs.x_is_r_plus_n);
    assert!(accepts(&inputs));
    let mut changed = inputs.clone();
    changed.x_is_r_plus_n = false;
    assert!(!accepts(&changed));
    let mut changed = inputs.clone();
    changed.y = p() - &inputs.y;
    assert!(!accepts(&changed));
    // r + N itself isn't a scalar, whether the flag says to add N to it or not.
    for flag in [false, true] {
        let mut changed = inputs.clone();
        changed.r = &inputs.r + n();
        changed.x_is_r_plus_n = flag;
        assert!(!accepts(&changed));
    }
    for attempt in Inputs::attempts(&q, &hash, &r, &(n() - 1)) {
        assert!(!accepts(&attempt));
    }
}

// The special cases of the point arithmetic

/// The sum of the verifier, step for step, with the same coordinates and special cases, which
/// counts how often each case is taken.
#[derive(Default)]
struct Mirror {
    cases: BTreeMap<&'static str, usize>,
}

type Jacobian = (BigInt, BigInt, BigInt);

impl Mirror {
    fn double(&mut self, (x1, y1, z1): &Jacobian) -> Jacobian {
        let p = p();
        if z1.is_zero() {
            *self
                .cases
                .entry("doubling the point at infinity")
                .or_default() += 1;
        }
        let zz = modulo(&(z1 * z1), p);
        let m = modulo(&(3 * (x1 - &zz) * (x1 + &zz)), p);
        let yy = modulo(&(y1 * y1), p);
        let s = 4 * x1 * &yy;
        let x = modulo(&(&m * &m - &s - &s), p);
        let y = modulo(&(m * (s - &x) - 8 * &yy * &yy), p);
        (x, y, modulo(&(2 * y1 * z1), p))
    }

    fn add(&mut self, point: &Jacobian, x2: &BigInt, y2: &BigInt) -> Jacobian {
        let p = p();
        let (x1, y1, z1) = point;
        let zz = modulo(&(z1 * z1), p);
        let h = modulo(&(x2 * &zz - x1), p);
        let z = modulo(&(z1 * &h), p);
        let r = modulo(&(y2 * z1 * &zz - y1), p);
        if z.is_zero() {
            if z1.is_zero() {
                *self
                    .cases
                    .entry("adding to the point at infinity")
                    .or_default() += 1;
                return (x2.clone(), y2.clone(), BigInt::one());
            }
            if r.is_zero() {
                *self.cases.entry("adding a point to itself").or_default() += 1;
                return self.double(point);
            }
            *self
                .cases
                .entry("adding a point to its negative")
                .or_default() += 1;
            return (BigInt::zero(), BigInt::zero(), BigInt::zero());
        }
        let hh = modulo(&(&h * &h), p);
        let hhh = modulo(&(&h * &hh), p);
        let v = x1 * &hh;
        let x = modulo(&(&r * &r - &hhh - &v - &v), p);
        let y = modulo(&(r * (v - &x) - y1 * hhh), p);
        (x, y, z)
    }

    fn sum(&mut self, scalars: &[BigInt; 4], points: &[(BigInt, BigInt); 4]) -> Jacobian {
        if scalars.iter().all(Zero::is_zero) {
            return (BigInt::zero(), BigInt::zero(), BigInt::zero());
        }
        let lows = scalars.each_ref().map(|k| k & BigInt::from(3));
        let rests = std::array::from_fn(|i| {
            if lows[i] == BigInt::from(3) {
                (&scalars[i] + 1) >> 1
            } else {
                &scalars[i] >> 1
            }
        });
        let rest = self.sum(&rests, points);
        let mut point = self.double(&rest);
        for (low, (x, y)) in lows.iter().zip(points) {
            if low == &BigInt::one() {
                point = self.add(&point, x, y);
            } else if low == &BigInt::from(3) {
                point = self.add(&point, x, &-y);
            }
        }
        point
    }

    fn accepts(&mut self, inputs: &Inputs) -> bool {
        let n = n();
        let balanced = |k: BigInt| if &k + &k >= *n { k - n } else { k };
        let x = if inputs.x_is_r_plus_n {
            &inputs.r + n
        } else {
            inputs.r.clone()
        };
        let t = &inputs.multiplier;
        let e = modulo(&(t * hash_int(&inputs.hash)), n);
        let a = modulo(&(t * &inputs.r), n);
        let b = modulo(&(t * &inputs.s), n);
        let h = H.clone();
        let scalars = [&e % pow2(192), e >> 192, balanced(a), -balanced(b)];
        let points = [
            CURVE.g.clone(),
            h,
            inputs.key.clone(),
            (x, inputs.y.clone()),
        ];
        self.sum(&scalars, &points).2.is_zero()
    }
}

#[test]
fn the_special_cases_of_addition() {
    // Keys that are small multiples of G and H, whose points meet those of G and H in the sum, and
    // nonces and multipliers that make the scalars collide. Every signature is valid, and each
    // special case of the addition is taken by some of them.
    let mut mirror = Mirror::default();
    let mut jobs = Vec::new();
    let two_192 = pow2(192);
    for secret in [
        BigInt::one(),
        n() - 1,
        BigInt::from(2),
        n() - 2,
        BigInt::from(3),
        two_192.clone(),
        n() - &two_192,
        &two_192 + 1,
        &two_192 - 1,
    ] {
        let key = Key::new(secret.clone());
        for index in 0..2 {
            let hash = sha256(format!("special {secret} {index}").as_bytes());
            let mut last = None;
            for nonce in [
                scalar(&format!("special nonce {secret} {index}")),
                BigInt::one(),
                BigInt::from(2),
                n() - 1,
                two_192.clone(),
                secret.clone(),
            ] {
                let (r, s) = key.sign(&hash, &nonce);
                for multiplier in [
                    None,
                    Some(BigInt::one()),
                    Some(s.clone()),
                    Some(inverse(&s, n())),
                    Some(n() - 1),
                ] {
                    let inputs = Inputs::complete(&key.point, &hash, &r, &s, multiplier).unwrap();
                    assert!(mirror.accepts(&inputs));
                    jobs.push((format!("{secret} {index} {nonce}"), inputs, true));
                }
                last = Some((r, s));
            }
            // And not for another hash.
            let (r, s) = last.unwrap();
            let another = sha256(&hash);
            for attempt in Inputs::attempts(&key.point, &another, &r, &s) {
                assert!(!mirror.accepts(&attempt));
                jobs.push((format!("{secret} {index} another"), attempt, false));
            }
        }
    }
    assert!(jobs.len() > 500);
    check_all(&jobs);
    // Every sum also adds to the point at infinity and doubles it at its first steps, so those
    // cases are always taken; these two are the ones the keys and nonces above are chosen for.
    for case in ["adding a point to itself", "adding a point to its negative"] {
        assert!(
            mirror.cases.get(case).copied().unwrap_or_default() > 10,
            "{case}: {:?}",
            mirror.cases
        );
    }
}

// Project Wycheproof

/// r and s from a signature in DER, if it's in DER: a sequence of two positive integers, each in
/// as few bytes as it fits in, with nothing after it.
fn parse_der(signature: &[u8]) -> Option<(BigInt, BigInt)> {
    fn length(bytes: &[u8]) -> Option<(usize, &[u8])> {
        match bytes {
            [length @ 0..=0x7f, rest @ ..] => Some((*length as usize, rest)),
            [0x81, length @ 0x80..=0xff, rest @ ..] => Some((*length as usize, rest)),
            _ => None,
        }
    }
    fn integer(bytes: &[u8]) -> Option<(BigInt, &[u8])> {
        let [0x02, rest @ ..] = bytes else {
            return None;
        };
        let (length, rest) = length(rest)?;
        if length == 0 || rest.len() < length {
            return None;
        }
        let (content, rest) = rest.split_at(length);
        // Negative, or with a leading zero byte that isn't needed.
        if content[0] & 0x80 != 0
            || (content.len() > 1 && content[0] == 0 && content[1] & 0x80 == 0)
        {
            return None;
        }
        Some((hash_int(content), rest))
    }
    let [0x30, rest @ ..] = signature else {
        return None;
    };
    let (length, rest) = length(rest)?;
    if rest.len() != length {
        return None;
    }
    let (r, rest) = integer(rest)?;
    let (s, rest) = integer(rest)?;
    rest.is_empty().then_some((r, s))
}

fn wycheproof(name: &str, tests: usize, valid: usize) {
    let path = test_dir().join("wycheproof").join(name);
    let vectors: Value = serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap();
    let der = vectors["schema"] == "ecdsa_verify_schema_v1.json";
    let (mut valid_count, mut invalid_count) = (0, 0);
    // What the verifier is expected to say of each input.
    let mut jobs = Vec::<(String, Inputs, bool)>::new();
    for group in vectors["testGroups"].as_array().unwrap() {
        let uncompressed =
            hex::decode(group["publicKey"]["uncompressed"].as_str().unwrap()).unwrap();
        assert_eq!((uncompressed[0], uncompressed.len()), (4, 97));
        let key = (
            hash_int(&uncompressed[1..49]),
            hash_int(&uncompressed[49..]),
        );
        for test in group["tests"].as_array().unwrap() {
            let id = &test["tcId"];
            let message = hex::decode(test["msg"].as_str().unwrap()).unwrap();
            let mut hash = match group["sha"].as_str().unwrap() {
                "SHA-256" => Sha256::digest(&message).to_vec(),
                "SHA-384" => Sha384::digest(&message).to_vec(),
                "SHA-512" => Sha512::digest(&message).to_vec(),
                other => panic!("{other}"),
            };
            // ECDSA takes the leftmost bits of a hash that's longer than the order.
            hash.truncate(48);
            let signature = hex::decode(test["sig"].as_str().unwrap()).unwrap();
            let expected = test["result"].as_str().unwrap();
            assert!(matches!(expected, "valid" | "invalid"));
            if expected == "valid" {
                valid_count += 1;
            } else {
                invalid_count += 1;
            }

            let decoded = if der {
                parse_der(&signature)
            } else if signature.len() == 96 {
                Some((hash_int(&signature[..48]), hash_int(&signature[48..])))
            } else {
                None
            };
            let Some((r, s)) = decoded else {
                // There's no r and s to give the verifier.
                assert_eq!(expected, "invalid", "{id}");
                continue;
            };

            if expected == "valid" {
                for multiplier in [None, Some(BigInt::one())] {
                    let inputs = Inputs::complete(&key, &hash, &r, &s, multiplier)
                        .unwrap_or_else(|| panic!("{id}: the reference refuses it"));
                    jobs.push((id.to_string(), inputs, true));
                }
            } else {
                assert!(
                    signature_point(&key, &hash, &r, &s).is_none(),
                    "{id}: the reference accepts it"
                );
                for attempt in Inputs::few_attempts(&key, &hash, &r, &s) {
                    jobs.push((id.to_string(), attempt, false));
                }
            }
        }
    }

    check_all(&jobs);

    assert_eq!(valid_count + invalid_count, tests);
    assert_eq!(tests, vectors["numberOfTests"].as_u64().unwrap() as usize);
    assert_eq!(valid_count, valid);
}

#[test]
fn wycheproof_sha256_der() {
    wycheproof("ecdsa_secp384r1_sha256_test.json", 472, 162);
}

#[test]
fn wycheproof_sha384_p1363() {
    wycheproof("ecdsa_secp384r1_sha384_p1363_test.json", 280, 193);
}

#[test]
fn wycheproof_sha512_p1363() {
    wycheproof("ecdsa_secp384r1_sha512_p1363_test.json", 318, 230);
}

// Costs

#[test]
fn costs() {
    let key = test_key();
    let program = PROGRAM.len() as u64;
    let mut runtime = Vec::new();
    for index in 0..16 {
        let inputs = valid(&key, &format!("cost {index}"));
        let (outcome, cost) = run(&inputs);
        assert_eq!(outcome, Outcome::Accepted);
        runtime.push(cost);
    }
    runtime.sort_unstable();
    let mut inputs = valid(&key, "cost");
    inputs.multiplier = BigInt::one();
    let (_, without_multiplier) = run(&inputs);
    println!(
        "program: {program} bytes ({} cost); runtime: {} to {} (median {}); with a multiplier of 1: {without_multiplier}",
        program * COST_PER_BYTE,
        runtime[0],
        runtime[runtime.len() - 1],
        runtime[runtime.len() / 2],
    );
    // The short multiplier halves the length of the sum.
    assert!(runtime[runtime.len() - 1] * 5 < without_multiplier * 4);
}
