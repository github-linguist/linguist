// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! The numbers that steer a path.

ghost { use Rattle.optics.specs.Throws as spec };
ghost { from Rattle.plain.specs.Lines use line };
ghost { from native.List use get_or };

pub const THROWS: u16 = 17 * 17;

/// Each throw's faces lie on a line modulo 17, and one line goes through any two points.
/// Within a face, the line's slope picks the place.
fn line(throw: u16, i: u16) -> u16
    requires { throw < 289 × i < 16 }
    ensures { result ≡ get_or (line throw) i 0 }
{
    let (slope, start) = (throw / 17, throw % 17);
    ((slope * i + start) % 17 * 17 + slope) * 227
}

pub fn shifted(noise: &[[u16; 16]], pixel: u32, throw: u16) -> [u16; 16]
    requires { throw < 289 }
    ensures { (i : ℕ) → get_or result i 0 ≡ spec.shifted noise.now pixel (line throw) i }
{
    let shift = if noise.is_empty() {
        [0; 16]
    } else {
        noise[pixel as usize % noise.len()]
    };
    let mut dice = [0; 16];
    for i in 0..16 {
        dice[i] = line(throw, i as u16).wrapping_add(shift[i]);
    }
    dice
}
