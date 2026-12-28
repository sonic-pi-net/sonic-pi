// SPDX-License-Identifier: AGPL-3.0-or-later
//! Patterns for addresses, as OSC has them: `*` is any run of characters, `?` is any one, `[abc]`, `[a-c]` and `[!abc]`
//! are one from a set, and `{kick,snare}` is one of some words. None but the last can match a `/`.
//!
//! One question is asked of them: is there a name that both of these match? A plain address is a pattern that matches
//! only itself, so that says whether an address matches a pattern, and also whether a source that writes at one pattern
//! could write something another waits for.

use alloc::vec;
use alloc::vec::Vec;

/// Characters, as ranges of their numbers.
type Set = Vec<(u32, u32)>;

const MOST: u32 = char::MAX as u32;
const SLASH: (u32, u32) = ('/' as u32, '/' as u32);

/// Every character that isn't in `set`.
fn all_but(mut set: Set) -> Set {
    set.sort_unstable();
    let (mut out, mut from) = (Set::new(), 0);
    for (lo, hi) in set {
        if lo > from {
            out.push((from, lo - 1));
        }
        from = from.max(hi + 1);
    }
    if from <= MOST {
        out.push((from, MOST));
    }
    out
}

/// What is between `[` and `]`.
fn set(body: &[char]) -> Set {
    let (not, mut rest) = match body {
        ['!', rest @ ..] => (true, rest),
        _ => (false, body),
    };
    let mut set = Set::new();
    while let [c, more @ ..] = rest {
        let (hi, more) = match more {
            ['-', hi, more @ ..] => (hi, more),
            _ => (c, more),
        };
        if c <= hi {
            set.push((*c as u32, *hi as u32));
        }
        rest = more;
    }
    if !not {
        set = all_but(set);
    }
    set.push(SLASH);
    all_but(set)
}

/// A pattern as places, and the ways on from each: past one character, or past none. It starts at the first place and
/// has matched at the last.
#[derive(Clone, Debug)]
pub(crate) struct Pattern {
    past_one: Vec<Vec<(Set, usize)>>,
    past_none: Vec<Vec<usize>>,
}

pub(crate) fn is_pattern(name: &str) -> bool {
    name.contains(['*', '?', '[', '{'])
}

impl Pattern {
    /// Matches `name` and nothing else.
    pub(crate) fn plain(name: &str) -> Self {
        let mut p = Pattern::empty();
        p.word(name.chars());
        p
    }

    pub(crate) fn new(text: &str) -> Self {
        let text: Vec<char> = text.chars().collect();
        let mut p = Pattern::empty();
        let mut rest = &text[..];
        while let [c, more @ ..] = rest {
            // one that is never closed goes on to the end
            let upto = |close: char| {
                let end = more.iter().position(|&c| c == close).unwrap_or(more.len());
                (&more[..end], more.get(end + 1..).unwrap_or(&[]))
            };
            rest = more;
            match c {
                '*' => {
                    let here = p.last();
                    p.past_one[here].push((all_but(vec![SLASH]), here));
                    let next = p.place();
                    p.past_none[here].push(next);
                }
                '?' => p.one(all_but(vec![SLASH])),
                '[' => {
                    let (body, after) = upto(']');
                    p.one(set(body));
                    rest = after;
                }
                '{' => {
                    let (body, after) = upto('}');
                    let here = p.last();
                    let ends: Vec<usize> = body
                        .split(|&c| c == ',')
                        .map(|word| {
                            let start = p.place();
                            p.past_none[here].push(start);
                            p.word(word.iter().copied());
                            p.last()
                        })
                        .collect();
                    let next = p.place();
                    ends.into_iter().for_each(|end| p.past_none[end].push(next));
                    rest = after;
                }
                c => p.word([*c]),
            }
        }
        p
    }

    fn empty() -> Self {
        Pattern { past_one: vec![Vec::new()], past_none: vec![Vec::new()] }
    }

    fn last(&self) -> usize {
        self.past_one.len() - 1
    }

    fn place(&mut self) -> usize {
        self.past_one.push(Vec::new());
        self.past_none.push(Vec::new());
        self.last()
    }

    /// On past one of `set`.
    fn one(&mut self, set: Set) {
        let here = self.last();
        let next = self.place();
        self.past_one[here].push((set, next));
    }

    fn word(&mut self, word: impl IntoIterator<Item = char>) {
        word.into_iter().for_each(|c| self.one(vec![(c as u32, c as u32)]));
    }

    /// Whether some name matches both. Each pair of places is looked at once, so no pattern can make this take for ever.
    pub(crate) fn meets(&self, other: &Pattern) -> bool {
        let wide = other.past_one.len();
        let mut seen = vec![false; self.past_one.len() * wide];
        let mut to_do = vec![(0, 0)];
        while let Some((a, b)) = to_do.pop() {
            if core::mem::replace(&mut seen[a * wide + b], true) {
                continue;
            }
            if (a, b) == (self.last(), other.last()) {
                return true;
            }
            to_do.extend(self.past_none[a].iter().map(|&a| (a, b)));
            to_do.extend(other.past_none[b].iter().map(|&b| (a, b)));
            for (x, a) in &self.past_one[a] {
                for (y, b) in &other.past_one[b] {
                    if x.iter().any(|x| y.iter().any(|y| x.0.max(y.0) <= x.1.min(y.1))) {
                        to_do.push((*a, *b));
                    }
                }
            }
        }
        false
    }
}
