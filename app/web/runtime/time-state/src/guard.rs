// SPDX-License-Identifier: AGPL-3.0-or-later
//! What a `get` or a `sync` can ask of a value, such as "a velocity over 80".
//!
//! The scheduler runs a guard, whenever it likes and as often as it likes, and not the thread that wrote it. So a guard
//! is not code from the thread. It is a graph from a fixed set of steps, made once, like a synthdef, and what the thread
//! knows is handed to it each time. A step can only look at the ones before it, so there are no loops. It sees the entry
//! and nothing else: not the time, nor any other entry, nor what it saw before. So the answer for an entry is always the
//! same, which is what the model asks of one (`Pat.val` and `Guard.val`).

use crate::data::Data;
use crate::store::Addr;
use alloc::sync::Arc;
use alloc::vec::Vec;

/// The number of a step before this one.
pub type At = u16;

#[derive(Clone, Debug, PartialEq)]
pub enum Step {
    /// The entry's value.
    Value,
    /// One part of its address, from 0: in `/midi:keys/note_on`, `midi:keys` and `note_on`.
    Part(u16),
    /// What the thread handed over.
    Arg(u16),
    Const(Data),
    /// One of a list, from 0, or from the end if it is less than that.
    Item(At, i32),
    /// What a map has for this.
    Key(At, Data),
    /// Of a list, a map or some text.
    Len(At),
    Is(At, Kind),
    Equal(At, At),
    Less(At, At),
    AtMost(At, At),
    /// The second only counts if the first is true.
    And(At, At),
    /// The second only counts if the first is false.
    Or(At, At),
    Not(At),
    Add(At, At),
    Sub(At, At),
    Mul(At, At),
    /// What is left after dividing, with the sign of the second, as in Ruby.
    Rem(At, At),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    Nil,
    Bool,
    Number,
    Symbol,
    Text,
    List,
    Map,
}

/// The most steps a guard can have.
pub const MOST_STEPS: usize = 1024;

/// A guard, and what the thread handed to it. The last step is the answer.
#[derive(Clone, Debug, PartialEq)]
pub struct Guard {
    steps: Arc<[Step]>,
    needs: usize,
    args: Arc<[Data]>,
}

/// An address or a pattern, and what is asked of a value there.
#[derive(Clone, Debug, PartialEq)]
pub struct Ask {
    pub at: Addr,
    pub guard: Option<Guard>,
}

impl From<Addr> for Ask {
    fn from(at: Addr) -> Self {
        Ask { at, guard: None }
    }
}

/// What a step came to.
#[derive(Clone)]
enum Got<'a> {
    Seen(&'a Data),
    Made(Data),
}

impl Got<'_> {
    fn data(&self) -> &Data {
        match self {
            Got::Seen(d) => d,
            Got::Made(d) => d,
        }
    }
}

fn number(a: &Data, b: &Data, whole: fn(i64, i64) -> Option<i64>, float: fn(f64, f64) -> f64) -> Option<Data> {
    match (a, b) {
        (Data::Int(a), Data::Int(b)) => whole(*a, *b).map(Data::Int),
        _ => Some(Data::Float(float(a.float()?, b.float()?))),
    }
}

fn whole_rem(a: i64, b: i64) -> Option<i64> {
    let r = a.checked_rem(b)?;
    Some(if r != 0 && (r < 0) != (b < 0) { r + b } else { r })
}

fn float_rem(a: f64, b: f64) -> f64 {
    let r = a % b;
    if r != 0.0 && (r < 0.0) != (b < 0.0) { r + b } else { r }
}

fn less(a: &Data, b: &Data) -> Option<bool> {
    match (a, b) {
        (Data::Int(a), Data::Int(b)) => Some(a < b),
        (Data::Text { text: a, .. }, Data::Text { text: b, .. }) => Some(a < b),
        _ => Some(a.float()? < b.float()?),
    }
}

impl Guard {
    /// None if there are no steps, or too many, or one looks at itself or a later one.
    pub fn new(steps: Vec<Step>) -> Option<Self> {
        use Step::*;
        let looks_back = |(i, step): (usize, &Step)| match *step {
            Value | Part(_) | Arg(_) | Const(_) => true,
            Item(a, _) | Key(a, _) | Len(a) | Is(a, _) | Not(a) => (a as usize) < i,
            Equal(a, b) | Less(a, b) | AtMost(a, b) | And(a, b) | Or(a, b) | Add(a, b) | Sub(a, b) | Mul(a, b) | Rem(a, b) => {
                (a.max(b) as usize) < i
            }
        };
        if steps.is_empty() || steps.len() > MOST_STEPS || !steps.iter().enumerate().all(looks_back) {
            return None;
        }
        let needs = steps.iter().map(|s| if let Arg(i) = s { *i as usize + 1 } else { 0 }).max().unwrap_or(0);
        Some(Guard { steps: steps.into(), needs, args: [].into() })
    }

    /// The same guard, handed `args`. None if it looks at more than that.
    pub fn with(&self, args: Arc<[Data]>) -> Option<Self> {
        (args.len() >= self.needs).then(|| Guard { steps: self.steps.clone(), needs: self.needs, args })
    }

    /// Whether it takes `val`, at the address called `name`. If it can't be worked out, it doesn't.
    pub(crate) fn takes(&self, name: &str, val: Option<&Data>) -> bool {
        let mut done: Vec<Option<Got>> = Vec::with_capacity(self.steps.len());
        for step in &*self.steps {
            let got = self.step(step, name, val, &done);
            done.push(got);
        }
        matches!(done.last(), Some(Some(got)) if matches!(got.data(), Data::Bool(true)))
    }

    fn step<'a>(&'a self, step: &'a Step, name: &str, val: Option<&'a Data>, done: &[Option<Got<'a>>]) -> Option<Got<'a>> {
        let at = |i: At| done[i as usize].as_ref().map(Got::data);
        let truth = |i: At| match at(i) {
            Some(Data::Bool(b)) => Some(*b),
            _ => None,
        };
        // part of something seen is seen. Nothing makes a list or a map, so there is never part of one that was made
        let seen = |i: At| match done[i as usize] {
            Some(Got::Seen(d)) => Some(d),
            _ => None,
        };
        let made = match step {
            Step::Value => return val.map(Got::Seen),
            Step::Arg(i) => return self.args.get(*i as usize).map(Got::Seen),
            Step::Const(d) => return Some(Got::Seen(d)),
            Step::Item(a, i) => {
                let Data::List(l) = seen(*a)? else { return None };
                let i = if *i < 0 { l.len().checked_sub(i.unsigned_abs() as usize)? } else { *i as usize };
                return l.get(i).map(Got::Seen);
            }
            Step::Key(a, k) => {
                let Data::Map(m) = seen(*a)? else { return None };
                return m.iter().find(|(key, _)| key == k).map(|(_, v)| Got::Seen(v));
            }
            Step::Part(i) => Data::text(name.strip_prefix('/').unwrap_or(name).split('/').nth(*i as usize)?),
            Step::Len(a) => Data::Int(match at(*a)? {
                Data::List(l) => l.len(),
                Data::Map(m) => m.len(),
                Data::Text { text, .. } => text.chars().count(),
                _ => return None,
            } as i64),
            Step::Is(a, kind) => Data::Bool(
                *kind
                    == match at(*a)? {
                        Data::Nil => Kind::Nil,
                        Data::Bool(_) => Kind::Bool,
                        Data::Int(_) | Data::Float(_) => Kind::Number,
                        Data::Symbol(_) => Kind::Symbol,
                        Data::Text { .. } => Kind::Text,
                        Data::List(_) => Kind::List,
                        Data::Map(_) => Kind::Map,
                    },
            ),
            Step::Equal(a, b) => Data::Bool(at(*a)? == at(*b)?),
            Step::Less(a, b) => Data::Bool(less(at(*a)?, at(*b)?)?),
            Step::AtMost(a, b) => Data::Bool(less(at(*a)?, at(*b)?)? || at(*a)? == at(*b)?),
            Step::And(a, b) => Data::Bool(truth(*a)? && truth(*b)?),
            Step::Or(a, b) => Data::Bool(truth(*a)? || truth(*b)?),
            Step::Not(a) => Data::Bool(!truth(*a)?),
            Step::Add(a, b) => number(at(*a)?, at(*b)?, i64::checked_add, |a, b| a + b)?,
            Step::Sub(a, b) => number(at(*a)?, at(*b)?, i64::checked_sub, |a, b| a - b)?,
            Step::Mul(a, b) => number(at(*a)?, at(*b)?, i64::checked_mul, |a, b| a * b)?,
            Step::Rem(a, b) => number(at(*a)?, at(*b)?, whole_rem, float_rem)?,
        };
        Some(Got::Made(made))
    }
}
