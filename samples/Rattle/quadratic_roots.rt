// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! A root of `a x² + b x + c`, first on plain floats and then on `MaybeNan`.

use core::num::MaybeNan;

/// An operation on plain floats must be proved not to give a NaN. The bounds keep every product finite,
/// since subtracting one infinity from another would give one.
#[total]
pub fn root(a: f64, b: f64, c: f64) -> Option<f64>
    requires { specs.IsModerate a × specs.IsModerate b × specs.IsModerate c }
    requires { specs.IsNonzero a }
    ensures value { result ≡ specs.root a b c }
    ensures not_nan { specs.HasNoNan result }
{
    let discriminant = b * b - 4.0 * a * c;
    if discriminant < 0.0 {
        return None;
    }
    Some((discriminant.sqrt() - b) / (2.0 * a))
}

/// This needs no precondition, and is still a function of its arguments.
#[total]
pub fn root_or_nan(a: f64, b: f64, c: f64) -> MaybeNan<f64>
    ensures { result ≡ specs.formula a b c }
{
    let (a, b, c) = (MaybeNan::new(a), MaybeNan::new(b), MaybeNan::new(c));
    let discriminant = b * b - MaybeNan::new(4.0) * a * c;
    (discriminant.sqrt() - b) / (MaybeNan::new(2.0) * a)
}

/// A NaN's sign and payload aren't determined, but its exponent is.
#[total]
pub fn exponent(value: MaybeNan<f64>) -> u64
    ensures { specs.IsNan value → result ≡ 2047 }
{
    (value.to_bits() >> 52) & 2047
}
