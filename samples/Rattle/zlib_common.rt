// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! What both decoders and both writers of blocks share.

#![total]

mod bits;
mod code;
mod output;
mod tables;
mod target;

pub use bits::Bits;
pub use code::Code;
pub use output::{SLACK, copy, copy_exact, copy_short};
pub use tables::{
    distance_base, distance_extra, distance_symbol, fixed_distances, fixed_lengths, length_base,
    length_extra, length_symbol, order, reversed_byte,
};
pub use target::Target;
use bytes::load16;

/// Why a stream wasn't decoded.
#[derive(Clone, Copy, Debug)]
pub enum Error {
    Invalid,
    /// The data doesn't fit, or the stream is invalid.
    TooSmall,
}

/// Decodes a stored block. The output so far is the window up to `end`.
pub fn stored(
    input: &[u8],
    bits: Bits,
    window: &mut [u8],
    end: usize,
) -> Result<(Bits, usize), Error>
    requires reads { specs.Reads input.now bits 0 }
    requires end { end ≤ length window.old }
    ensures {
        specs.Gives (specs.block 0 (specs.unread input.now bits) (take end window.old)) input.now window.new result
    }
{
    let at = bits.byte();
    if input.len() - at < 4 {
        return Err(Error::Invalid);
    }
    let len = load16(input, at) as usize;
    if len + load16(input, at + 2) as usize != 0xffff || input.len() - at - 4 < len {
        return Err(Error::Invalid);
    }
    if window.len() - end < len {
        return Err(Error::TooSmall);
    }
    bytes::put(window, end, input.split_at(at + 4).1.split_at(len).0);
    let after = Bits {
        word: 0,
        count: 0,
        next: at + 4 + len,
    };
    Ok((after, end + len))
}
