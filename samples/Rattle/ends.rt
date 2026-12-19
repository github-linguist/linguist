// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! The first and last elements of a slice.

use super::{MutSlice, RefSlice};

impl<'a, T> RefSlice<'a, T> {
    #[inline]
    pub const fn is_empty(self) -> bool
        ensures { result ≡ eqb (length self.now) 0 }
    {
        self.len() == 0
    }

    #[inline]
    pub const fn first(self) -> Option<&'a T>
        ensures { specs.slice.Gets (0 < length self.now) (λ it. specs.slice.HasAt self.now 0 it.now) result }
    {
        if self.len() == 0 {
            return None;
        }
        Some(&self[0])
    }

    #[inline]
    pub const fn last(self) -> Option<&'a T>
        ensures {
            let len = length self.now in
            specs.slice.Gets (0 < len) (λ it. specs.slice.HasAt self.now (len - 1) it.now) result
        }
    {
        let len = self.len();
        if len == 0 {
            return None;
        }
        Some(&self[len - 1])
    }

    pub const fn split_first(self) -> Option<(&'a T, &'a [T])>
        ensures { specs.slice.Gets (0 < length self.now) (λ it. self.now ≡ it.0.now ∷ it.1.now) result }
    {
        if self.len() == 0 {
            return None;
        }
        Some((&self[0], self.split_at(1).1))
    }

    pub const fn split_last(self) -> Option<(&'a T, &'a [T])>
        ensures { specs.slice.Gets (0 < length self.now) (λ it. self.now ≡ it.1.now ++ [ it.0.now ]) result }
    {
        let len = self.len();
        if len == 0 {
            return None;
        }
        let last = len - 1;
        Some((&self[last], self.split_at(last).0))
    }

    pub const fn split_at_checked(self, middle: usize) -> Option<(&'a [T], &'a [T])>
        ensures {
            specs.slice.Gets (middle ≤ length self.now)
                (λ it. (it.0.now ≡ take middle self.now) × (it.1.now ≡ drop middle self.now)) result
        }
    {
        if self.len() < middle {
            return None;
        }
        Some(self.split_at(middle))
    }
}

impl<'a, T> MutSlice<'a, T> {
    #[inline]
    pub fn first_mut(self) -> Option<&'a mut T>
        ensures {
            specs.slice.GetsOr (0 < length self.old) (specs.slice.LendsAt self 0) (specs.slice.IsKept self) result
        }
    {
        if self.len() == 0 {
            return None;
        }
        Some(MutSlice::index_mut(self, 0))
    }

    #[inline]
    pub fn last_mut(self) -> Option<&'a mut T>
        ensures {
            let len = length self.old in
            specs.slice.GetsOr (0 < len) (specs.slice.LendsAt self (len - 1)) (specs.slice.IsKept self) result
        }
    {
        let len = self.len();
        if len == 0 {
            return None;
        }
        Some(MutSlice::index_mut(self, len - 1))
    }
}
