// SPDX-License-Identifier: AGPL-3.0-or-later
//! Fractions too big for 128 bits, for the middle of a sum. Nothing here is kept: `Frac::settle` turns the answer back
//! into a `Rat`. Every sum in this crate stays under 600 bits, whatever `Rat`s go in: the longest is
//! `at + (b - c) * p`, then times the tick.

use crate::rat::{Limit, Rat, FAR};
use core::cmp::Ordering;

const N: usize = 10;

/// A whole number of up to 640 bits, lowest part first.
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Wide([u64; N]);

impl Wide {
    const ZERO: Wide = Wide([0; N]);

    pub fn from(x: u128) -> Wide {
        let mut w = Wide::ZERO;
        w.0[0] = x as u64;
        w.0[1] = (x >> 64) as u64;
        w
    }

    fn small(&self) -> Option<u128> {
        self.0[2..].iter().all(|&x| x == 0).then(|| self.0[0] as u128 | (self.0[1] as u128) << 64)
    }

    fn is_zero(&self) -> bool {
        *self == Wide::ZERO
    }

    fn bits(&self) -> usize {
        self.0.iter().rposition(|&x| x != 0).map_or(0, |i| i * 64 + 64 - self.0[i].leading_zeros() as usize)
    }

    fn zeros(&self) -> usize {
        self.0.iter().position(|&x| x != 0).map_or(0, |i| i * 64 + self.0[i].trailing_zeros() as usize)
    }

    fn plus(mut self, b: Wide) -> Wide {
        let mut carry = false;
        for i in 0..N {
            let (s, c1) = self.0[i].overflowing_add(b.0[i]);
            let (s, c2) = s.overflowing_add(carry as u64);
            self.0[i] = s;
            carry = c1 | c2;
        }
        debug_assert!(!carry);
        self
    }

    /// `self - b`, for `b` no bigger.
    fn minus(mut self, b: Wide) -> Wide {
        let mut borrow = false;
        for i in 0..N {
            let (s, c1) = self.0[i].overflowing_sub(b.0[i]);
            let (s, c2) = s.overflowing_sub(borrow as u64);
            self.0[i] = s;
            borrow = c1 | c2;
        }
        debug_assert!(!borrow);
        self
    }

    pub fn times(self, b: Wide) -> Wide {
        debug_assert!(self.bits() + b.bits() <= N * 64);
        let mut r = Wide::ZERO;
        for i in 0..N {
            let mut carry = 0u128;
            for j in 0..N - i {
                let x = self.0[i] as u128 * b.0[j] as u128 + r.0[i + j] as u128 + carry;
                r.0[i + j] = x as u64;
                carry = x >> 64;
            }
        }
        r
    }

    fn up(self, by: usize) -> Wide {
        let (limbs, bits) = (by / 64, by % 64);
        let mut r = Wide::ZERO;
        for i in (limbs..N).rev() {
            r.0[i] = self.0[i - limbs] << bits;
            if bits > 0 && i > limbs {
                r.0[i] |= self.0[i - limbs - 1] >> (64 - bits);
            }
        }
        r
    }

    fn down(self, by: usize) -> Wide {
        let (limbs, bits) = (by / 64, by % 64);
        let mut r = Wide::ZERO;
        for i in 0..N.saturating_sub(limbs) {
            r.0[i] = self.0[i + limbs] >> bits;
            if bits > 0 && i + limbs + 1 < N {
                r.0[i] |= self.0[i + limbs + 1] << (64 - bits);
            }
        }
        r
    }

    /// How many times `d` goes into it, and what is left.
    pub fn over(self, d: Wide) -> (Wide, Wide) {
        let (mut q, mut r) = (Wide::ZERO, Wide::ZERO);
        for i in (0..self.bits()).rev() {
            r = r.up(1);
            r.0[0] |= self.0[i / 64] >> (i % 64) & 1;
            if r >= d {
                r = r.minus(d);
                q.0[i / 64] |= 1 << (i % 64);
            }
        }
        (q, r)
    }

    fn gcd(mut self, mut b: Wide) -> Wide {
        if self.is_zero() {
            return b;
        }
        if b.is_zero() {
            return self;
        }
        let both = self.zeros().min(b.zeros());
        self = self.down(self.zeros());
        loop {
            b = b.down(b.zeros());
            if self > b {
                core::mem::swap(&mut self, &mut b);
            }
            b = b.minus(self);
            if b.is_zero() {
                return self.up(both);
            }
        }
    }
}

impl Ord for Wide {
    fn cmp(&self, b: &Wide) -> Ordering {
        self.0.iter().rev().cmp(b.0.iter().rev())
    }
}
impl PartialOrd for Wide {
    fn partial_cmp(&self, b: &Wide) -> Option<Ordering> {
        Some(self.cmp(b))
    }
}

/// A fraction, not in lowest terms.
#[derive(Clone, Copy)]
pub struct Frac {
    pub neg: bool,
    pub num: Wide,
    pub den: Wide,
}

impl From<Rat> for Frac {
    fn from(x: Rat) -> Frac {
        Frac { neg: x.num() < 0, num: Wide::from(x.num().unsigned_abs()), den: Wide::from(x.den().unsigned_abs()) }
    }
}

impl Frac {
    pub fn plus(self, b: Frac) -> Frac {
        let (x, y) = (self.num.times(b.den), b.num.times(self.den));
        let den = self.den.times(b.den);
        if self.neg == b.neg {
            Frac { neg: self.neg, num: x.plus(y), den }
        } else if x >= y {
            Frac { neg: self.neg, num: x.minus(y), den }
        } else {
            Frac { neg: b.neg, num: y.minus(x), den }
        }
    }

    pub fn minus(self, b: Frac) -> Frac {
        self.plus(Frac { neg: !b.neg, ..b })
    }

    pub fn times(self, b: Frac) -> Frac {
        Frac { neg: self.neg != b.neg, num: self.num.times(b.num), den: self.den.times(b.den) }
    }

    /// `self / b`, for `b` not 0.
    pub fn over(self, b: Frac) -> Frac {
        Frac { neg: self.neg != b.neg, num: self.num.times(b.den), den: self.den.times(b.num) }
    }

    /// Up to a whole number.
    pub fn ceil(self) -> Frac {
        let (q, r) = self.num.over(self.den);
        let num = if r.is_zero() || self.neg { q } else { q.plus(Wide::from(1)) };
        Frac { neg: self.neg, num, den: Wide::from(1) }
    }

    /// In lowest terms if that fits. Otherwise rounded up to a tick.
    pub fn settle(self, limit: Limit) -> Rat {
        if self.num.is_zero() {
            return Rat::ZERO;
        }
        let sign = |x: i128| if self.neg { -x } else { x };
        let g = self.num.gcd(self.den);
        let (num, den) = (self.num.over(g).0, self.den.over(g).0);
        if let (Some(n), Some(d)) = (num.small(), den.small()) {
            if let (Ok(n), Ok(d)) = (i128::try_from(n), i128::try_from(d)) {
                if d as u128 <= limit.top {
                    return Rat::lowest(sign(n), d);
                }
            }
        }
        let tick = limit.tick.max(1);
        let (q, r) = num.times(Wide::from(tick as u128)).over(den);
        let q = if r.is_zero() || self.neg { q } else { q.plus(Wide::from(1)) };
        match q.small().and_then(|q| i128::try_from(q).ok()) {
            Some(q) => Rat::new(sign(q), tick as i128),
            None => Rat::from(sign(FAR)),
        }
    }
}
