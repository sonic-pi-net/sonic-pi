// SPDX-License-Identifier: AGPL-3.0-or-later
//! Exact fractions, for times and beats. A beat at 130 bpm is not a whole number of anything a clock counts, so two
//! threads that add up the same sleeps in different steps only meet if nothing is rounded (decision D15).

use crate::wide::Frac;
use core::cmp::Ordering;
use core::fmt;
use core::ops::{Add, Neg, Sub};

/// A fraction in lowest terms.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Rat {
    num: i128,
    den: i128, // over 0
}

/// How big a bottom number is kept. A bigger one is rounded up to a whole number of ticks. The rule looks only at the
/// number, so the same number is rounded the same way everywhere.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Limit {
    pub top: u128,
    pub tick: u64,
}

impl Limit {
    /// For what a thread keeps. 80 bits leave the top number room for a session of 2^47 seconds. A tick is a
    /// picosecond.
    pub const KEPT: Limit = Limit { top: 1 << 80, tick: 1_000_000_000_000 };
    /// For a sum of two kept numbers: as much as there is room for.
    pub(crate) const ROOM: Limit = Limit { top: i128::MAX as u128, tick: 1_000_000_000_000 };
}

/// Further off than any session. A number too big to hold becomes this.
pub(crate) const FAR: i128 = 1 << 64;

/// A number in the code is the nearest one of these parts (D15). Up to six decimal places are exact, and so are
/// thirds, sevenths, ninths, elevenths, thirteenths and 256ths.
const PARTS: i128 = 36_036_000_000;

fn gcd(a: u128, b: u128) -> u128 {
    if a == 0 || b == 0 {
        return a | b;
    }
    let both = (a | b).trailing_zeros();
    let (mut a, mut b) = (a >> a.trailing_zeros(), b);
    loop {
        b >>= b.trailing_zeros();
        if a > b {
            core::mem::swap(&mut a, &mut b);
        }
        b -= a;
        if b == 0 {
            return a << both;
        }
    }
}

impl Rat {
    pub const ZERO: Rat = Rat { num: 0, den: 1 };
    pub const ONE: Rat = Rat { num: 1, den: 1 };

    /// `num / den`, given in lowest terms.
    pub(crate) const fn part(num: i128, den: i128) -> Rat {
        Rat { num, den }
    }

    /// `num / den`, for `den` over 0. For numbers written in the source: it panics on any other. One from a program
    /// comes in by `from_f64`.
    pub fn new(num: i128, den: i128) -> Rat {
        assert!(den > 0, "a fraction's bottom number is over 0");
        let g = gcd(num.unsigned_abs(), den as u128) as i128;
        Rat { num: num / g, den: den / g }
    }

    /// Already in lowest terms.
    pub(crate) fn lowest(num: i128, den: i128) -> Rat {
        Rat { num, den }
    }

    pub fn num(self) -> i128 {
        self.num
    }
    pub fn den(self) -> i128 {
        self.den
    }

    /// A number from the code. None for one that isn't a number.
    pub fn from_f64(x: f64) -> Option<Rat> {
        if !x.is_finite() {
            return None;
        }
        let bits = x.to_bits();
        let neg = bits >> 63 == 1;
        let power = (bits >> 52 & 0x7ff) as i32;
        let part = (bits & ((1 << 52) - 1)) as i128;
        // the number is `whole` times 2 to the `power`
        let (whole, power) = if power == 0 { (part, -1074) } else { (part | 1 << 52, power - 1075) };
        let parts = if power > 11 {
            FAR * PARTS
        } else if power >= 0 {
            (whole << power) * PARTS
        } else if power < -120 {
            0
        } else {
            // the nearest: add a half, and round down
            let x = whole * PARTS;
            (x + (1i128 << (-power - 1))) >> -power
        };
        Some(Rat::new(if neg { -parts } else { parts }, PARTS))
    }

    /// The first of `at`, `at + step`, `at - step` and so on that isn't more than `near` before `from`. `step` is over 0.
    pub(crate) fn first_of(at: Rat, step: Rat, from: Rat, near: Rat, limit: Limit) -> Rat {
        let (at, step) = (Frac::from(at), Frac::from(step));
        let n = Frac::from(from).minus(near.into()).minus(at).over(step).ceil();
        at.plus(n.times(step)).settle(limit)
    }

    /// Whether it is within `r` of 0.
    pub(crate) fn within(self, r: Rat) -> bool {
        self <= r && -self <= r
    }

    /// The nearest a float gets.
    pub fn to_f64(self) -> f64 {
        let whole = self.num.div_euclid(self.den);
        whole as f64 + self.num.rem_euclid(self.den) as f64 / self.den as f64
    }

    fn quick_add(self, b: Rat) -> Option<Rat> {
        let g = gcd(self.den as u128, b.den as u128) as i128;
        let num = self.num.checked_mul(b.den / g)?.checked_add(b.num.checked_mul(self.den / g)?)?;
        let h = gcd(num.unsigned_abs(), g as u128) as i128;
        if num == i128::MIN {
            return None; // it has no opposite
        }
        Some(Rat { num: num / h, den: (self.den / g).checked_mul(b.den / h)? })
    }

    fn quick_mul(self, b: Rat) -> Option<Rat> {
        let g = gcd(self.num.unsigned_abs(), b.den as u128) as i128;
        let h = gcd(b.num.unsigned_abs(), self.den as u128) as i128;
        let num = (self.num / g).checked_mul(b.num / h).filter(|n| *n != i128::MIN)?;
        Some(Rat { num, den: (self.den / h).checked_mul(b.den / g)? })
    }

    fn flip(self) -> Rat {
        debug_assert!(self.num > 0);
        Rat { num: self.den, den: self.num }
    }

    /// `at + (b - c) * p`, rounded once at the end if it must be.
    pub fn along(at: Rat, b: Rat, c: Rat, p: Rat, limit: Limit) -> Rat {
        let quick = || b.quick_add(-c)?.quick_mul(p)?.quick_add(at);
        match quick() {
            Some(x) if x.den as u128 <= limit.top => x,
            _ => Frac::from(at).plus(Frac::from(b).minus(c.into()).times(p.into())).settle(limit),
        }
    }

    /// `at + (b - c) / p`, for `p` over 0, rounded once at the end if it must be.
    pub fn along_over(at: Rat, b: Rat, c: Rat, p: Rat, limit: Limit) -> Rat {
        Rat::along(at, b, c, p.flip(), limit)
    }

    /// `(a - b) / (c - d)`, for `c` over `d`.
    pub fn slope(a: Rat, b: Rat, c: Rat, d: Rat, limit: Limit) -> Rat {
        Frac::from(a).minus(b.into()).over(Frac::from(c).minus(d.into())).settle(limit)
    }
}

impl From<i128> for Rat {
    fn from(x: i128) -> Rat {
        Rat { num: x, den: 1 }
    }
}

/// Exact while there is room, which there is for a kept number and one from the code.
impl Add for Rat {
    type Output = Rat;
    fn add(self, b: Rat) -> Rat {
        self.quick_add(b).unwrap_or_else(|| Frac::from(self).plus(b.into()).settle(Limit::ROOM))
    }
}
impl Neg for Rat {
    type Output = Rat;
    fn neg(self) -> Rat {
        Rat { num: -self.num, den: self.den }
    }
}
impl Sub for Rat {
    type Output = Rat;
    fn sub(self, b: Rat) -> Rat {
        self + -b
    }
}

impl Ord for Rat {
    fn cmp(&self, b: &Rat) -> Ordering {
        if self.den == b.den {
            return self.num.cmp(&b.num);
        }
        match (self.num.checked_mul(b.den), b.num.checked_mul(self.den)) {
            (Some(x), Some(y)) => x.cmp(&y),
            _ => {
                let (x, y) = (Frac::from(*self), Frac::from(*b));
                match (x.neg, y.neg) {
                    (true, false) => Ordering::Less,
                    (false, true) => Ordering::Greater,
                    (neg, _) => {
                        let up = x.num.times(y.den).cmp(&y.num.times(x.den));
                        if neg { up.reverse() } else { up }
                    }
                }
            }
        }
    }
}
impl PartialOrd for Rat {
    fn partial_cmp(&self, b: &Rat) -> Option<Ordering> {
        Some(self.cmp(b))
    }
}

impl fmt::Display for Rat {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        if self.den == 1 { write!(f, "{}", self.num) } else { write!(f, "{}/{}", self.num, self.den) }
    }
}
impl fmt::Debug for Rat {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        fmt::Display::fmt(self, f)
    }
}
