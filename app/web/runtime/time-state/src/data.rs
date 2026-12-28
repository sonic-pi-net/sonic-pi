// SPDX-License-Identifier: AGPL-3.0-or-later
//! Values that Time State can read, and not just keep. None of them can change once it is made.

use alloc::sync::Arc;

#[derive(Clone, Debug)]
pub enum Data {
    Nil,
    Bool(bool),
    Int(i64),
    Float(f64),
    Symbol(Arc<str>),
    /// Text, with the language it is in if it is a piece of some other one.
    Text { lang: Option<Arc<str>>, text: Arc<str> },
    List(Arc<[Data]>),
    Map(Arc<[(Data, Data)]>),
}

/// What a guard can see of a host's value. A host that keeps its values to itself has nothing to show, and then no guard
/// takes them.
pub trait Plain: Clone {
    fn data(&self) -> Option<&Data> {
        None
    }
}

impl Plain for Data {
    fn data(&self) -> Option<&Data> {
        Some(self)
    }
}

// a host's own numbers for its values
impl Plain for () {}
impl Plain for i32 {}
impl Plain for i64 {}
impl Plain for i128 {}
impl Plain for alloc::string::String {}

impl Data {
    pub fn text(text: &str) -> Data {
        Data::Text { lang: None, text: text.into() }
    }

    pub(crate) fn float(&self) -> Option<f64> {
        match self {
            Data::Int(n) => Some(*n as f64),
            Data::Float(x) => Some(*x),
            _ => None,
        }
    }
}

/// As Ruby's `==`: a whole number equals the same float, and two maps are equal in any order.
impl PartialEq for Data {
    fn eq(&self, other: &Data) -> bool {
        use Data::*;
        match (self, other) {
            (Nil, Nil) => true,
            (Bool(a), Bool(b)) => a == b,
            (Int(a), Int(b)) => a == b,
            (Int(_) | Float(_), Int(_) | Float(_)) => self.float() == other.float(),
            (Symbol(a), Symbol(b)) => a == b,
            (Text { lang: k, text: a }, Text { lang: l, text: b }) => k == l && a == b,
            (List(a), List(b)) => a == b,
            (Map(a), Map(b)) => a.len() == b.len() && a.iter().all(|x| b.contains(x)),
            _ => false,
        }
    }
}
