// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! `count` as a method of the adapters that call a function. It hides `Iterator`'s, which is generic
//! and so can't say when it ends. `Filter` has a loop of its own.

use crate::intrinsics::wrapping_add;
use crate::iter::{FilterMap, Map, TakeWhile};
use crate::marker::Unconditional;

#[inline]
#[partial]
#[never_panics]
fn tally<T: Drop, I: Iterator<Item = T> + Drop>(mut items: I) -> usize
    ensures { specs.iter.Folds I-Iterator.next_gives (specs.iter.Plain specs.results.Tallies) items tt 0 result }
    total_if {
        specs.ending.RunsOut I-Iterator.remaining (I-Iterator.next-total_if this-call) items
        × ((x : _) → T-Drop.drop-total_if this-call x)
        × ((x : _) → I-Drop.drop-total_if this-call x)
    }
{
    let mut count = 0;
    while let Some(_item) = items.next() {
        count = wrapping_add(count, 1);
    }
    count
}

impl<B: Drop, I: Iterator, F: FnMut(I::Item) -> B + Unconditional> Map<I, F> {
    #[inline]
    #[partial]
    #[never_panics]
    pub fn count(self) -> usize
    where
        Self: Drop,
        ensures value {
            specs.iter.Folds (specs.iter.Maps I-Iterator.next_gives F-FnMut.post)
                (specs.iter.Plain specs.results.Tallies) self tt 0 result
        }
        total_if {
            specs.ending.RunsOut I-Iterator.remaining (I-Iterator.next-total_if this-call) self.source
            × ((f : _) (x : _) → F-FnMut.call_mut-total_if this-call f x)
            × ((x : _) → B-Drop.drop-total_if this-call x)
            × ((x : _) → Map-Drop.drop-total_if this-call x)
        }
    {
        tally(self)
    }
}

impl<B: Drop, I: Iterator, F: FnMut(I::Item) -> Option<B> + Unconditional> FilterMap<I, F> {
    #[inline]
    #[partial]
    #[never_panics]
    pub fn count(self) -> usize
    where
        Self: Drop,
        ensures value {
            specs.iter.Folds (specs.iter.SeeksMapped I-Iterator.next_gives F-FnMut.post)
                (specs.iter.Plain specs.results.Tallies) self tt 0 result
        }
        total_if {
            specs.ending.RunsOut I-Iterator.remaining (I-Iterator.next-total_if this-call) self.source
            × ((f : _) (x : _) → F-FnMut.call_mut-total_if this-call f x)
            × ((x : _) → B-Drop.drop-total_if this-call x)
            × ((x : _) → FilterMap-Drop.drop-total_if this-call x)
        }
    {
        tally(self)
    }
}

impl<T: Drop, I: Iterator<Item = T>, P: FnMut(&T) -> bool + Unconditional> TakeWhile<I, P> {
    #[inline]
    #[partial]
    #[never_panics]
    pub fn count(self) -> usize
    where
        Self: Drop,
        ensures value {
            specs.iter.Folds (specs.iter.TakesWhile I-Iterator.next_gives (specs.iter.AtRef P-FnMut.post))
                (specs.iter.Plain specs.results.Tallies) self tt 0 result
        }
        total_if {
            specs.ending.RunsOut I-Iterator.remaining (I-Iterator.next-total_if this-call) self.source
            × ((f : _) (x : _) → P-FnMut.call_mut-total_if this-call f x)
            × ((x : _) → T-Drop.drop-total_if this-call x)
            × ((x : _) → TakeWhile-Drop.drop-total_if this-call x)
        }
    {
        tally(self)
    }
}
