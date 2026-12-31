// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! What `min_by_key` and `max_by_key` share.

#[partial]
#[never_panics]
pub(super) fn extreme_by_key<T, K, I, F>(mut iter: I, mut key_of: F, wants_least: bool) -> Option<(K, T)>
where
    T: Drop,
    K: Ord + Drop,
    I: Iterator<Item = T> + Drop,
    F: FnMut(&T) -> K + Unconditional + Drop,
    ensures {
        specs.results.ReducesByKey (cond wants_least specs.results.lesser specs.results.greater) K-Ord.cmp
            (specs.iter.AtRef F-FnMut.post) I-Iterator.next_gives iter key_of result
    }
    total_if {
        specs.ending.RunsOut I-Iterator.remaining (I-Iterator.next-total_if this-call) iter
        × ((f : _) (x : _) → F-FnMut.call_mut-total_if this-call f x)
        × ((x : _) (y : _) → K-Ord.cmp-total_if this-call x y)
        × ((x : _) → K-Drop.drop-total_if this-call x)
        × ((x : _) → F-Drop.drop-total_if this-call x)
        × ((x : _) → I-Drop.drop-total_if this-call x)
        × ((x : _) → T-Drop.drop-total_if this-call x)
    }
{
    let first = iter.next()?;
    let mut best = (key_of(&first), first);
    while let Some(item) = iter.next() {
        let next = (key_of(&item), item);
        if K::cmp(&best.0, &next.0).is_gt() == wants_least {
            best = next;
        }
    }
    Some(best)
}
