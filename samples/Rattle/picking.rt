// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! More ways to pick elements by their positions.

use super::{MutSlice, RefSlice, SliceIndex};

impl<'a, T> RefSlice<'a, T> {
    #[inline]
    pub unsafe fn get_unchecked<I: SliceIndex<Self>>(self, index: I) -> I::Output
        requires { I-SliceIndex.fits index self }
        ensures { I-SliceIndex.picks index self result }
    {
        index.index(self)
    }

    /// Unlike `split_at`, it has no check in the dialect either.
    #[inline]
    pub const unsafe fn split_at_unchecked(self, middle: usize) -> (&'a [T], &'a [T])
        requires { middle ≤ length self.now }
        ensures front { result.0.now ≡ take middle self.now }
        ensures rest { result.1.now ≡ drop middle self.now }
    {
        self.split_at(middle)
    }
}

impl<'a, T> MutSlice<'a, T> {
    #[inline]
    pub const unsafe fn split_at_mut_unchecked(self, middle: usize) -> (&'a mut [T], &'a mut [T])
        requires { middle ≤ length self.old }
        ensures front { result.0.old ≡ take middle self.old }
        ensures rest { result.1.old ≡ drop middle self.old }
        ensures writes_back { self.new ≡ result.0.new ++ result.1.new }
    {
        self.split_at_mut(middle)
    }

    #[inline]
    pub unsafe fn get_unchecked_mut<I: SliceIndex<Self>>(self, index: I) -> I::Output
        requires { I-SliceIndex.fits index self }
        ensures { I-SliceIndex.picks index self result }
    {
        pick(index, self)
    }
}

/// A direct call would reborrow a `&mut [T]`, which is then another slice to the contract.
#[inline]
fn pick<I: SliceIndex<S>, S>(index: I, slice: S) -> I::Output
    requires { I-SliceIndex.fits index slice }
    ensures { I-SliceIndex.picks index slice result }
{
    index.index(slice)
}
