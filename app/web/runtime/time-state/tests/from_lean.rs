// SPDX-License-Identifier: AGPL-3.0-or-later
//! Sessions the Lean model made up, with what it says must happen in each. Everything has to match: what each thread
//! read, when each note is heard, where each thread ends, and every entry with its key.
//! `scripts/from-lean.sh` makes them.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;
use time_state::*;

// Reading the file: one case to a line, in brackets

#[derive(Clone, PartialEq)]
enum S {
    A(String),
    L(Vec<S>),
}
use S::{A, L};

impl S {
    fn parse(line: &str) -> S {
        let mut open = vec![vec![]];
        for t in line.replace('(', " ( ").replace(')', " ) ").split_whitespace() {
            match t {
                "(" => open.push(vec![]),
                ")" => {
                    let l = open.pop().unwrap();
                    open.last_mut().unwrap().push(L(l));
                }
                t => open.last_mut().unwrap().push(A(t.into())),
            }
        }
        open.pop().unwrap().remove(0)
    }
    fn list(&self) -> &[S] {
        match self {
            L(l) => l,
            A(a) => panic!("a list, not {a}"),
        }
    }
    fn str(&self) -> &str {
        match self {
            A(a) => a,
            L(_) => panic!("a word, not {self}"),
        }
    }
    fn int(&self) -> i128 {
        self.str().parse().unwrap()
    }
    fn rat(&self) -> Rat {
        let (n, d) = self.str().split_once('/').unwrap_or((self.str(), "1"));
        Rat::new(n.parse().unwrap(), d.parse().unwrap())
    }
    fn key(&self) -> Key {
        let [time, round, prio, name, path, n] = self.list() else { panic!("a key, not {self}") };
        let path = path.list().iter().map(|x| x.int() as u32).collect();
        Key { time: time.rat(), round: round.int() as u32, prio: prio.int() as i32, name: letters(name), path, n: n.int() as u64 }
    }
}
impl std::fmt::Display for S {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            A(a) => f.write_str(a),
            L(l) => {
                f.write_char('(')?;
                for (i, x) in l.iter().enumerate() {
                    write!(f, "{}{x}", if i > 0 { " " } else { "" })?;
                }
                f.write_char(')')
            }
        }
    }
}

/// A source is named after the number it has in the model.
fn path(p: &[u32]) -> String {
    if let [u32::MAX, name @ ..] = p {
        let name: String = name.iter().map(|b| *b as u8 as char).collect();
        return format!("({})", name.parse::<u32>().unwrap());
    }
    format!("({})", p.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(" "))
}
/// The model has names as lists of letters, each a number.
fn letters(name: &S) -> Name {
    name.list().iter().map(|c| char::from_u32(c.int() as u32).unwrap()).collect::<String>().into()
}
fn key(k: &Key) -> String {
    let name: Vec<_> = k.name.chars().map(|c| (c as u32).to_string()).collect();
    format!("({} {} {} ({}) {} {})", k.time, k.round, k.prio, name.join(" "), path(&k.path), k.n)
}
fn seen(k: Option<&Key>) -> String {
    k.map_or("-".into(), key)
}

/// The model's threads are at its level 0 unless they say, which is the highest priority here.
const TOP: u8 = 9;
fn level(n: u8) -> Priority {
    Priority::new(TOP - n).unwrap()
}

/// Every case in the file: how many there were, and the first that didn't match.
fn each(kind: &str, least: usize, mut run: impl FnMut(&[S]) -> (String, String)) {
    let file = format!("{}/tests/from-lean/{kind}.txt", env!("CARGO_MANIFEST_DIR"));
    let text = std::fs::read_to_string(&file).unwrap_or_else(|e| panic!("{file}: {e}. Run scripts/from-lean.sh"));
    let (mut n, mut wrong, mut first) = (0, 0, None);
    for line in text.lines() {
        n += 1;
        let case = S::parse(line);
        let (got, want) = run(case.list());
        if got != want {
            wrong += 1;
            first.get_or_insert_with(|| format!("case {n}\n{line}\n\nRust: {got}\n\nLean: {want}"));
        }
    }
    assert!(n >= least, "only {n} cases of {kind}");
    if let Some(first) = first {
        panic!("{kind}: {wrong} of {n} don't match. The first, {first}");
    }
    println!("{kind}: {n} cases match");
}

/// What a thread did and where it was when it ended, by its path.
type Ends = BTreeMap<Path, String>;

fn show(ends: Ends, entries: Vec<(Key, String)>) -> String {
    let mut entries = entries;
    entries.sort_by(|a, b| a.0.cmp(&b.0));
    let threads: Vec<_> = ends.into_values().collect();
    let entries: Vec<_> = entries.into_iter().map(|e| e.1).collect();
    format!("({}) ({})", threads.join(" "), entries.join(" "))
}

/// The model lists threads in the order they started. Here they go by path.
fn want(threads: &S, entries: &S) -> String {
    let mut l = threads.list().to_vec();
    l.sort_by_key(|t| t.list()[0].list().iter().map(|x| x.int()).collect::<Vec<_>>());
    format!("{} {entries}", L(l))
}

// The small language: functions, live loops and Run

#[derive(Clone, PartialEq)]
enum LVal {
    Num(i128),
    Body(Vec<S>),
    /// How a `defonce` is getting on.
    Is(Doing),
}

struct LThread {
    todo: Vec<S>, // next last
    seen: Vec<String>,
    /// Its code goes wrong once it has done this many things.
    dies: usize,
}
fn lthread(body: &[S]) -> LThread {
    LThread { todo: todo(body), seen: vec![], dies: usize::MAX }
}

fn todo(b: &[S]) -> Vec<S> {
    b.iter().rev().cloned().collect()
}

impl Plain for LVal {}

type Small = Sched<LVal, LThread>;

fn at(s: &mut Small, names: &S) -> Vec<Addr> {
    names.list().iter().map(|a| s.addr(a.str())).collect()
}
/// The names a small-language case can use, to name the entries it ends with.
const SMALL: [&str; 16] = [
    "/a", "/b", "/run", "/def/f", "/def/g", "/def/live_loop_l", "/def/live_loop_m", "/live_loop/l", "/live_loop/m",
    "/thread/l", "/thread/m", "/c", "/live_loop/f", "/live_loop/g", "/once/f", "/once/g",
];
fn by_path<V: Plain, X>(s: &Sched<V, X>, p: &S) -> Tid {
    let p: Vec<_> = p.list().iter().map(|x| x.int() as u32).collect();
    s.threads().find(|(_, t)| *t.path == *p).expect("it is alive").0
}
fn killed(p: &[u32], did: &[String]) -> String {
    format!("({} killed ({}))", path(p), did.join(" "))
}

/// One source for everything from outside, made after the threads, as in the model.
fn outside(s: &mut Small, addrs: &[&str]) -> Source {
    let from = s.source(&format!("{:02}", s.threads().count()));
    for a in addrs {
        let a = s.addr(a);
        s.writes(from, a).unwrap();
    }
    from
}

fn lang(case: &[S]) -> (String, String) {
    let [_, window, threads, ops, ends, entries] = case else { panic!() };
    let mut s: Small = Sched::new(window.rat());
    let mut done = Ends::new();
    for th in threads.list() {
        s.start(th.list()[0].rat(), level(0), lthread(&th.list()[1..])).unwrap();
    }
    let from = outside(&mut s, &["/a", "/b", "/run"]);
    let val = |v: &S| match v {
        A(_) => LVal::Num(v.int()),
        L(l) => LVal::Body(l[1..].to_vec()),
    };
    for op in ops.list() {
        let op = op.list();
        match op[0].str() {
            "deliver" => {
                for e in &op[1..] {
                    let e = e.list();
                    let a = s.addr(e[0].str());
                    s.deliver(from, a, e[1].key().time, val(&e[2])).unwrap();
                }
            }
            "trim" => {
                assert_eq!(op[1].rat(), s.reached() - window.rat());
                s.trim();
            }
            "run" => {
                s.promise(from, op[1].rat()).unwrap();
                while let Some(woke) = s.next(op[1].rat()).unwrap() {
                    lang_turn(&mut s, &mut done, woke);
                }
            }
            "kill" => {
                let t = by_path(&s, &op[1]);
                let th = s.kill(t).unwrap();
                done.insert(th.path.clone(), killed(&th.path, &th.own.seen));
            }
            "dies" => {
                let t = by_path(&s, &op[1]);
                s.own_mut(t).unwrap().dies = op[2].int() as usize;
            }
            other => panic!("{other}"),
        }
    }
    for (_, t) in s.threads() {
        done.insert(t.path.clone(), line(&t.path, status(&t.status), t.time, t.round, t.n, &t.own.seen));
    }
    let names: BTreeMap<Addr, &str> = SMALL.iter().map(|n| (s.addr(n), *n)).collect();
    let name = |a: Addr| names[&a];
    let entries_now = s.store().entries().map(|e| {
        let v = match &e.val {
            LVal::Num(n) => n.to_string(),
            LVal::Is(how) => format!("{how:?}").to_lowercase(),
            LVal::Body(b) => L([vec![A("body".into())], b.clone()].concat()).to_string(),
        };
        (e.key.clone(), format!("({} {} {v})", name(e.addr), key(&e.key)))
    });
    (show(done, entries_now.collect()), want(ends, entries))
}

fn status(s: &Status) -> &'static str {
    match s {
        Status::Running | Status::Heard(..) => "running",
        Status::Waiting { .. } => "waiting",
    }
}
fn line(p: &[u32], status: &str, time: Rat, round: u32, n: u64, seen: &[String]) -> String {
    format!("({} {status} {time} {round} {n} ({}))", path(p), seen.join(" "))
}

fn put(s: &mut Small, name: String, val: LVal, ahead: Rat) {
    let a = s.addr(&name);
    s.set(a, val, ahead).unwrap();
}

/// Its `sync`, which is still the next thing it does, found `e`.
fn lang_hears(s: &mut Small, t: Tid, e: Entry<LVal>) {
    let th = s.own_mut(t).unwrap();
    th.seen.push(key(&e.key));
    let i = th.todo.pop().unwrap();
    if i.list()[0].str() == "serve" {
        th.todo.push(i);
        if let LVal::Body(b) = e.val {
            th.todo.push(L([vec![A("thread".into())], b].concat()));
        }
    }
}

fn lang_turn(s: &mut Small, done: &mut Ends, woke: Woke<LVal>) {
    let t = woke.thread;
    // what its `sync` found, if it was in one
    if let Some(e) = woke.saw {
        lang_hears(s, t, e);
    }
    let word = |w: &str, rest: &[S]| L([vec![A(w.into())], rest.to_vec()].concat());
    let zero = Rat::ZERO;
    loop {
        let mut stop = |s: &mut Small, how: &str| {
            let th = s.stop().unwrap();
            done.insert(th.path.clone(), line(&th.path, how, th.time, th.round, th.n, &th.own.seen));
        };
        let me = s.own_mut(t).unwrap();
        let next = if me.seen.len() >= me.dies { None } else { me.todo.pop() };
        let Some(i) = next else { return stop(s, "stopped") };
        let l = i.list().to_vec();
        let mut found = None;
        match l[0].str() {
            "set" => put(s, l[1].str().into(), LVal::Num(l[2].int()), l[3].rat()),
            "get" => {
                let from = at(s, &l[1]);
                match s.get(&from, l[2].rat()) {
                    Ok(e) => found = e,
                    // an error in the code, which ends it
                    Err(Refused::TooFarBack | Refused::Ahead) => return stop(s, "failed"),
                    Err(e) => panic!("{e:?}"),
                }
            }
            "sync" | "serve" => {
                let on = if l[0].str() == "serve" { vec![s.addr("/run")] } else { at(s, &l[1]) };
                s.own_mut(t).unwrap().todo.push(i);
                match s.sync(&on).unwrap() {
                    Some(e) => lang_hears(s, t, e),
                    None => return,
                }
                continue;
            }
            "sleep" => {
                let until = s.thread(t).unwrap().time + l[1].rat();
                s.own_mut(t).unwrap().seen.push("-".into());
                if s.sleep_until(until).unwrap() {
                    return;
                }
                continue;
            }
            "thread" => {
                s.spawn(None, lthread(&l[1..])).unwrap();
            }
            "loop-thread" => {
                s.spawn_loop(l[1].str(), None, lthread(&l[2..])).unwrap();
            }
            "define" => put(s, format!("/def/{}", l[1].str()), LVal::Body(l[2..].to_vec()), zero),
            "loop-cue" => {
                put(s, format!("/live_loop/{}", l[1].str()), LVal::Num(0), zero);
                s.own_mut(t).unwrap().todo.push(word("loop-call", &l[1..]));
            }
            "release" => put(s, format!("/thread/{}", l[1].str()), LVal::Num(0), zero),
            w @ ("call" | "loop-call") => {
                let f = if w == "call" { "/def/" } else { "/def/live_loop_" };
                let f = s.addr(&format!("{f}{}", l[1].str()));
                found = s.get(&[f], zero).unwrap();
                let th = s.own_mut(t).unwrap();
                match found.as_ref().map(|e| &e.val) {
                    Some(LVal::Body(b)) => {
                        if w == "loop-call" {
                            th.todo.push(word("loop-cue", &l[1..]));
                        }
                        th.todo.extend(todo(b));
                    }
                    // nothing by that name: an error ends the thread, once it has let go of its name
                    _ => {
                        th.todo.retain(|i| ["release", "once-done"].contains(&i.list()[0].str()));
                        for i in &mut th.todo {
                            if i.list()[0].str() == "once-done" {
                                *i = word("once-is", &[i.list()[1].clone(), A("free".into())]);
                            }
                        }
                    }
                }
            }
            w @ ("defonce" | "redo") => {
                let again = w == "redo";
                let (def, name) = (s.addr(&format!("/def/{}", l[1].str())), s.addr(&format!("/once/{}", l[1].str())));
                let doing = |v: &LVal| if let LVal::Is(d) = v { *d } else { Doing::Free };
                let looks = if again { vec![] } else { vec!["-".to_string()] };
                let me = s.own_mut(t).unwrap();
                let left = me.dies.saturating_sub(me.seen.len());
                let inside = me.todo.iter().any(|i| i.list()[0].str() == "once-done" && i.list()[1] == l[1]);
                // With `override: true` the model looks to see who has it even inside it. Here that needs no look.
                // And the model can end a thread between any two of the things this does, two or three of them. Here
                // they are one, so do only as many as it gets to.
                if again && (inside || left < 2) {
                    let e = s.get_so_far(&[name]).unwrap();
                    if inside {
                        assert!(matches!(s.once(def, name, LVal::Is(Doing::Running), doing, true).unwrap(), Once::Inside));
                    }
                    s.own_mut(t).unwrap().seen.push(seen(e.as_ref().map(|e| &e.key)));
                    continue;
                }
                if !again && left < 3 {
                    let e = s.get(&[def], zero).unwrap();
                    s.own_mut(t).unwrap().seen.push(seen(e.as_ref().map(|e| &e.key)));
                    if left == 2 && e.is_none() && !inside {
                        let e = s.get_so_far(&[name]).unwrap();
                        s.own_mut(t).unwrap().seen.push(seen(e.as_ref().map(|e| &e.key)));
                    }
                    continue;
                }
                match s.once(def, name, LVal::Is(Doing::Running), doing, again).unwrap() {
                    Once::Have(e) => found = Some(e),
                    Once::Inside => {}
                    Once::Yours(was) => {
                        let th = s.own_mut(t).unwrap();
                        // it looked for the function, then for who has it
                        th.seen.extend(looks.into_iter().chain([seen(was.as_ref().map(|e| &e.key))]));
                        th.todo.push(word("once-done", &[&l[1..2], l[3].list()].concat()));
                        th.todo.extend(todo(l[2].list()));
                    }
                    Once::Taken(e) => {
                        let th = s.own_mut(t).unwrap();
                        th.seen.extend(looks.into_iter().chain([key(&e.key)]));
                        th.todo.push(i);
                        th.todo.push(L(vec![A("sync".into()), L(vec![A(format!("/once/{}", l[1].str()))])]));
                        continue;
                    }
                }
            }
            "once-done" => {
                put(s, format!("/def/{}", l[1].str()), LVal::Body(l[2..].to_vec()), zero);
                s.own_mut(t).unwrap().todo.push(word("once-is", &[l[1].clone(), A("done".into())]));
            }
            "once-is" => {
                let how = if l[2].str() == "done" { Doing::Done } else { Doing::Free };
                put(s, format!("/once/{}", l[1].str()), LVal::Is(how), zero);
            }
            "start-named" => {
                let held = s.addr(&format!("/thread/{}", l[1].str()));
                found = s.get_so_far(&[held]).unwrap();
                if found.as_ref().map(|e| &e.val) != Some(&LVal::Num(1)) {
                    let th = s.own_mut(t).unwrap();
                    th.todo.push(word("loop-thread", &[&l[1..], &[word("release", &l[1..2])]].concat()));
                    let hold = format!("(set /thread/{} 1 0)", l[1].str());
                    th.todo.push(S::parse(&hold));
                }
            }
            other => panic!("{other}"),
        }
        s.own_mut(t).unwrap().seen.push(seen(found.as_ref().map(|e| &e.key)));
    }
}

#[test]
fn functions_and_live_loops() {
    each("lang", 2900, lang);
}

/// Threads die: asleep, in a `sync`, or partway through their turn. What they did stays, and nothing else changes.
#[test]
fn threads_that_die() {
    each("dying", 2900, lang);
}

// Guards on values

/// `/a`, `/b` or both, as a list or as a pattern, for a value of at least `lo`.
fn asks(s: &mut Sched<Data, GThread>, addrs: &S, lo: &S, pattern: bool) -> Vec<Ask> {
    let guard = lo.str().parse().ok().map(|lo| {
        let steps = vec![Step::Arg(0), Step::Value, Step::AtMost(0, 1)];
        Guard::new(steps).unwrap().with([Data::Int(lo)].into()).unwrap()
    });
    let at = match addrs.list() {
        [_, _] if pattern => vec![s.pattern("/[ab]")],
        l => l.iter().map(|a| s.addr(a.str())).collect(),
    };
    at.into_iter().map(|at| Ask { at, guard: guard.clone() }).collect()
}

struct GThread {
    todo: Vec<S>,
    seen: Vec<String>,
    /// In a `sync`, which gives what it wakes for.
    owed: bool,
}

fn guards(case: &[S], pattern: bool) -> (String, String) {
    let [_, window, threads, ops, ends, entries] = case else { panic!() };
    let mut s: Sched<Data, GThread> = Sched::new(window.rat());
    let mut done = Ends::new();
    for th in threads.list() {
        s.start(Rat::ZERO, level(th.list()[0].int() as u8), GThread { todo: th.list()[1..].to_vec(), seen: vec![], owed: false }).unwrap();
    }
    let from = s.source(&format!("{:02}", threads.list().len()));
    let (a, b) = (s.addr("/a"), s.addr("/b"));
    let all = if pattern { vec![s.pattern("/*")] } else { vec![a, b] };
    all.into_iter().for_each(|w| s.writes(from, w).unwrap());
    for op in ops.list() {
        let op = op.list();
        match op[0].str() {
            "deliver" => {
                for e in &op[1..] {
                    let e = e.list();
                    let at = s.addr(e[0].str());
                    s.deliver(from, at, e[1].key().time, Data::Int(e[2].int() as i64)).unwrap();
                }
            }
            "trim" => s.trim(),
            _ => {
                s.promise(from, op[1].rat()).unwrap();
                while let Some(woke) = s.next(op[1].rat()).unwrap() {
                    let own = s.own_mut(woke.thread).unwrap();
                    if std::mem::take(&mut own.owed) {
                        own.seen.push(seen(woke.saw.as_ref().map(|e| &e.key)));
                    }
                    while s.current().is_some() {
                        guards_step(&mut s, woke.thread, &mut done, pattern);
                    }
                }
            }
        }
    }
    for (_, t) in s.threads() {
        done.insert(t.path.clone(), line(&t.path, status(&t.status), t.time, t.round, t.n, &t.own.seen));
    }
    let entries_now = s.store().entries().map(|e| {
        let Data::Int(v) = e.val else { panic!() };
        (e.key.clone(), format!("({} {} {v})", if e.addr == a { "/a" } else { "/b" }, key(&e.key)))
    });
    (show(done, entries_now.collect()), want(ends, entries))
}

fn guards_step(s: &mut Sched<Data, GThread>, t: Tid, done: &mut Ends, pattern: bool) {
    let own = s.own_mut(t).unwrap();
    if own.todo.is_empty() {
        let th = s.stop().unwrap();
        done.insert(th.path.clone(), line(&th.path, "stopped", th.time, th.round, th.n, &th.own.seen));
        return;
    }
    let step = own.todo.remove(0);
    let step = step.list();
    let found = match step[0].str() {
        "set" => {
            let a = s.addr(step[1].str());
            s.set(a, Data::Int(step[2].int() as i64), Rat::ZERO).unwrap();
            None
        }
        "get" => {
            let asks = asks(s, &step[1], &step[2], pattern);
            s.get_if(&asks, step[3].rat()).unwrap()
        }
        "sync" => {
            let asks = asks(s, &step[1], &step[2], pattern);
            s.sync_if(&asks).unwrap()
        }
        _ => {
            let wake = s.thread(t).unwrap().time + step[1].rat();
            s.sleep_until(wake).unwrap();
            None
        }
    };
    // a sleep gives nothing, and is over as it begins
    let over = s.current().is_none() && step[0].str() == "sync";
    let own = s.own_mut(t).unwrap();
    if over {
        own.owed = true;
    } else {
        own.seen.push(seen(found.as_ref().map(|e| &e.key)));
    }
}

#[test]
fn guards_on_values() {
    each("guards", 2900, |case| guards(case, false));
}

/// The same, asked for by a pattern.
#[test]
fn guards_with_patterns() {
    each("guards", 2900, |case| guards(case, true));
}

// Beats and tempos

fn tline(l: &S) -> Line {
    let [at, beat, per] = l.list() else { panic!("a line, not {l}") };
    Line { at: at.rat(), beat: beat.rat(), per: per.rat() }
}
/// What a host keeps with a cue for `sync_bpm`, here packed into a number: its value, and its thread's BPM or else
/// the number of its clock. Nothing from outside is as big as `CUED`.
const CUED: i128 = 1 << 90;
fn cued(n: i128, by: Result<Rat, i128>) -> i128 {
    CUED + (n << 60) + by.map_or_else(|clock| clock, |p| (p.num() << 30) + p.den())
}
fn bpm_of(n: i128) -> (i128, Result<Rat, i128>) {
    let (n, by) = ((n - CUED) >> 60, n & ((1 << 60) - 1));
    (n, if by >> 30 == 0 { Err(by) } else { Ok(Rat::new(by >> 30, by & ((1 << 30) - 1))) })
}
/// `link` is 0, and `clock-1` is 1.
fn clock_number(s: &str) -> Option<i128> {
    if s == "link" { Some(0) } else { s.strip_prefix("clock-").map(|n| n.parse().unwrap()) }
}
fn clock_name(n: i128) -> String {
    if n == 0 { "link".into() } else { format!("clock-{n}") }
}
fn tval(v: &S) -> Value<i128> {
    match v {
        A(s) if s == "stopped" => Value::Play(None),
        A(_) => Value::Of(v.int()),
        L(l) if l[0].str() == "cued" => Value::Of(cued(l[1].int(), clock_number(l[2].str()).map_or_else(|| Ok(l[2].rat()), Err))),
        L(l) if l[0].str() == "playing" => Value::Play(Some(l[1].rat())),
        L(l) if l[0].str() == "warp" => Value::Warp(l[1].rat()),
        L(l) if l[0].str() == "bar" => Value::Bar { shift: l[1].rat(), led: l[2].str() == "true" },
        L(l) => Value::Tempo(l[1..].iter().rev().fold(Tempo::default(), |t, x| t.with(tline(x)))),
    }
}
fn tentry(name: &str, key: String, e: &Entry<Value<i128>>) -> String {
    let v = match &e.val {
        Value::Of(n) if *n >= CUED => {
            let (n, by) = bpm_of(*n);
            format!("(cued {n} {})", by.map_or_else(clock_name, |p| p.to_string()))
        }
        Value::Of(n) => n.to_string(),
        Value::Warp(w) => format!("(warp {w})"),
        Value::Ahead { lead, heard } => format!("(ahead {lead} {heard})"),
        Value::Play(None) => "stopped".into(),
        Value::Once(how) => panic!("{how:?}: there is no defonce in these"),
        Value::Play(Some(b)) => format!("(playing {b})"),
        Value::Bar { shift, led } => format!("(bar {shift} {led})"),
        Value::Tempo(t) => {
            format!("(tempo{})", t.lines().map(|l| format!(" ({} {} {})", l.at, l.beat, l.per)).collect::<String>())
        }
    };
    format!("({name} {key} {v})")
}

struct Tempos {
    s: Session<i128>,
    from: Vec<Source>,
    code: BTreeMap<Tid, (Vec<S>, Vec<String>)>,
    /// How often a thread had to wait for a promise partway through its turn.
    waits: usize,
    /// What each thread's last `sync` heard.
    heard: BTreeMap<Tid, Value<i128>>,
    /// The densities each thread was in.
    dense: BTreeMap<Tid, Vec<Rat>>,
    /// The `time_warp`s each thread is in.
    warps: BTreeMap<Tid, Vec<Warp>>,
    /// With how many things each thread has done. Without, there is what it is behind.
    counted: bool,
    done: Ends,
    /// Threads the session started for itself.
    hidden: BTreeSet<Path>,
    /// By number. The first is Link.
    clocks: Vec<Timeline>,
}

impl Tempos {
    /// `writes` is what each source from outside writes to.
    fn new(Window { beats, time }: Window, limit: Limit, threads: &S, writes: &[Vec<&str>]) -> Tempos {
        Tempos::of(Session::new(Rat::from(20), Rat::from(20), Window { beats, time }, limit).unwrap(), threads, writes)
    }

    fn of(mut s: Session<i128>, threads: &S, writes: &[Vec<&str>]) -> Tempos {
        let clocks = vec![Timeline::LINK, s.timeline("1"), s.timeline("2")];
        let start = |th: &S| (s.start(Rat::ZERO, level(0)).unwrap(), (todo(th.list()), vec![]));
        let code = threads.list().iter().map(start).collect();
        let mut from = vec![];
        for addrs in writes {
            from.push(s.source(&format!("{:02}", threads.list().len() + from.len())));
            for a in addrs {
                let a = s.addr(a);
                s.writes(from[from.len() - 1], a).unwrap();
            }
        }
        Tempos { code, s, from, waits: 0, heard: BTreeMap::new(), dense: BTreeMap::new(), warps: BTreeMap::new(), counted: true, done: Ends::new(), hidden: BTreeSet::new(), clocks }
    }

    fn clock(&self, name: &S) -> Timeline {
        self.clocks[clock_number(name.str()).unwrap() as usize]
    }

    /// The BPM of its own, or the number of the clock it goes by.
    fn goes_by(&self, t: Tid) -> Result<Rat, i128> {
        let c = self.s.sched().thread(t).unwrap().own;
        c.own.ok_or_else(|| self.clocks.iter().position(|on| *on == c.on).unwrap() as i128)
    }

    fn deliver(&mut self, from: usize, entries: &[S]) {
        for e in entries {
            let e = e.list();
            let a = self.s.addr(e[0].str());
            self.s.deliver(self.from[from], a, e[1].key().time, tval(&e[2])).unwrap();
        }
    }

    /// Everything from outside for before `up_to` is in, so nothing has to wait.
    fn run_all(&mut self, up_to: Rat) {
        for f in &self.from {
            self.s.promise(*f, up_to).unwrap();
        }
        self.run(up_to);
        assert_eq!(self.s.sched().reached(), up_to);
    }

    /// `Past`, `TooFarBack` and `Ahead` are errors in the code, and end the thread.
    fn fail(&mut self, t: Tid, how: &str) -> Result<bool, Refused> {
        self.ends(t, how);
        self.s.stop()?;
        Ok(false)
    }

    fn end(&mut self, t: Tid, stopped: bool) {
        let how = if stopped { "stopped" } else { status(&self.s.sched().thread(t).unwrap().status) };
        self.ends(t, how);
    }

    fn ends(&mut self, t: Tid, how: &str) {
        let th = self.s.sched().thread(t).unwrap();
        let c = th.own;
        let own = self.goes_by(t).map_or_else(clock_name, |p| p.to_string());
        let did = self.code[&t].1.join(" ");
        let text = if self.counted {
            format!("({} {how} {} {} {} {own} {} {} ({did}))", path(&th.path), th.time, th.round, th.n, c.beat, c.lead.unwrap_or(Rat::from(20)))
        } else {
            let lead = c.lead.map_or("-".into(), |l| l.to_string());
            let beat = c.own.map_or(c.beat.to_string(), |_| "-".into());
            format!("({} {how} {} {} {own} {beat} {lead} {} ({did}))", path(&th.path), th.time, th.round, c.behind)
        };
        self.done.insert(th.path.clone(), text);
    }

    fn run(&mut self, up_to: Rat) {
        while let Some(turn) = self.s.next(up_to).unwrap() {
            let t = turn.thread;
            if let Some(e) = turn.saw {
                let k = self.key(&e.key);
                    self.log(t, |now| format!("(cued {now} {k})"));
                self.heard.insert(t, e.val);
            }
            loop {
                let i = self.code[&t].0.last().cloned();
                match self.one(t) {
                    Ok(true) => {}
                    Ok(false) => break,
                    // it does that again once it can
                    Err(Refused::Wait) => {
                        self.waits += 1;
                        self.code.get_mut(&t).unwrap().0.extend(i);
                        break;
                    }
                    Err(e) => panic!("{e:?}"),
                }
            }
        }
    }

    fn key(&self, k: &Key) -> String {
        key(&Key { n: if self.counted { k.n } else { 0 }, ..k.clone() })
    }

    fn log(&mut self, t: Tid, f: impl FnOnce(Rat) -> String) {
        let now = self.s.sched().thread(t).unwrap().time;
        self.code.get_mut(&t).unwrap().1.push(f(now));
    }

    /// The thread's next instruction. False when its turn is over.
    fn one(&mut self, t: Tid) -> Result<bool, Refused> {
        let Some(i) = self.code.get_mut(&t).unwrap().0.pop() else {
            self.end(t, true);
            self.s.stop()?;
            return Ok(false);
        };
        let l = i.list();
        match l[0].str() {
            "set" => {
                let a = self.s.addr(l[1].str());
                let by = self.goes_by(t);
                match self.s.set(a, if self.counted { l[2].int() } else { cued(l[2].int(), by) }, Rat::ZERO) {
                    Err(Refused::Past) => return self.fail(t, "stopped"),
                    done => done?,
                }
                self.log(t, |now| format!("(set {now} {} {})", l[1], l[2]));
            }
            w @ ("get" | "sync" | "sync-bpm") => {
                let on: Vec<_> = l[1].list().iter().map(|a| self.s.addr(a.str())).collect();
                if w != "get" {
                    let e = match self.s.sync(&on) {
                        Err(Refused::Warped) => return self.fail(t, "stopped"),
                        done => done?,
                    };
                    if w == "sync-bpm" {
                        self.code.get_mut(&t).unwrap().0.push(L(vec![A("cues-bpm".into())]));
                    }
                    let Some(e) = e else { return Ok(false) };
                    let k = self.key(&e.key);
                    self.heard.insert(t, e.val);
                    self.log(t, |now| format!("(cued {now} {k})"));
                    return Ok(true);
                }
                let e = match self.s.get(&on, Rat::ZERO) {
                    Err(Refused::TooFarBack | Refused::Ahead) => return self.fail(t, "failed"),
                    done => done?,
                };
                let k = e.map_or("-".into(), |e| self.key(&e.key));
                self.log(t, |now| format!("(got {now} {k})"));
            }
            "play" => {
                let at = self.s.heard()?;
                self.log(t, |_| format!("(played {at} {})", l[1]));
            }
            "sleep" => return Ok(!self.s.sleep(l[1].rat())?),
            "use-bpm" => self.s.use_bpm(l[1].rat())?,
            "use-link" => self.s.use_link()?,
            "follow" => self.s.follow(self.clock(&l[1]))?,
            "use-real-time" => self.s.use_real_time()?,
            "use-lead" => self.s.use_lead((l[1].str() != "-").then(|| l[1].rat()))?,
            w @ ("set-lead" | "set-tempo") => {
                let per = l[1].rat();
                match if w == "set-lead" { self.s.set_lead(per) } else { self.s.set_link_tempo(per).map(|_| ()) } {
                    Err(Refused::Past) => return self.fail(t, "stopped"),
                    done => done?,
                }
                let new = self.s.sched().threads().filter(|(t, _)| !self.code.contains_key(t));
                self.hidden.extend(new.map(|(_, th)| th.path.clone()));
            }
            "cues-bpm" => match self.heard[&t] {
                Value::Of(n) if n >= CUED => match bpm_of(n).1 {
                    Ok(per) => self.s.use_bpm(per)?,
                    Err(clock) => self.s.follow(self.clocks[clock as usize])?,
                },
                _ => self.s.use_link()?,
            },
            "density" => {
                let was = self.s.with_density(l[1].rat())?;
                self.dense.entry(t).or_default().push(was);
                let todo = &mut self.code.get_mut(&t).unwrap().0;
                todo.push(L(vec![A("density-was".into())]));
                todo.extend(l[2..].iter().rev().cloned());
            }
            "density-was" => {
                let was = self.dense.get_mut(&t).unwrap().pop().unwrap();
                self.s.set_density(was)?;
            }
            "link" => return Ok(!self.s.link(l[1].rat(), l[2].rat())?),
            "meet" => return Ok(!self.s.meet(self.clock(&l[1]), l[2].rat(), l[3].rat())?),
            w @ ("link-sync" | "meet-sync") => {
                let (on, l) = if w == "meet-sync" { (self.clock(&l[1]), &l[1..]) } else { (Timeline::LINK, l) };
                return match self.s.meet_sync(on, l[1].rat(), l[2].rat()) {
                    Err(Refused::Warped) => self.fail(t, "stopped"),
                    asleep => Ok(!asleep?),
                };
            }
            "thread" => {
                let child = self.s.spawn(None)?;
                self.code.insert(child, (todo(&l[1..]), vec![]));
            }
            "warp" => {
                let was = self.s.warp()?;
                self.warps.entry(t).or_default().push(was);
                let todo = &mut self.code.get_mut(&t).unwrap().0;
                todo.push(L(vec![A("unwarp".into())]));
                todo.extend(l[2..].iter().rev().cloned());
                todo.push(L(vec![A("sleep".into()), l[1].clone()]));
            }
            "unwarp" => {
                let was = self.warps.get_mut(&t).unwrap().pop().unwrap();
                self.s.unwarp(was)?;
            }
            other => panic!("{other}"),
        }
        Ok(true)
    }

    /// The threads of the model's that a host sees here.
    fn seen(&self, ends: &S) -> S {
        let hidden: Vec<String> = self.hidden.iter().map(|p| path(p)).collect();
        L(ends.list().iter().filter(|e| !hidden.contains(&e.list()[0].to_string())).cloned().collect())
    }

    fn finish(mut self, names: &[&str]) -> String {
        for t in self.s.sched().threads().map(|(t, _)| t).filter(|t| self.code.contains_key(t)).collect::<Vec<_>>() {
            self.end(t, false);
        }
        let names: BTreeMap<_, _> = names.iter().map(|n| (self.s.addr(n), *n)).collect();
        let entries = self.s.sched().store().entries().map(|e| (e.key.clone(), tentry(names[&e.addr], self.key(&e.key), &e))).collect();
        show(self.done, entries)
    }
}

const NAMES: [&str; 17] = [
    "/a", "/b", "/link/tempo", "/warp", "/link/bar", "/link/start", "/link/stop", //
    "/clock/1/tempo", "/clock/1/bar", "/clock/1/start", "/clock/1/stop", //
    "/clock/2/tempo", "/clock/2/bar", "/clock/2/start", "/clock/2/stop", "/sched-ahead", "/live_loop/a",
];
/// All of those that come from outside.
const OUTSIDE: usize = 15;

fn tempo(case: &[S]) -> (String, String) {
    let [_, top, tick, window, threads, ops, ends, entries] = case else { panic!() };
    let limit = Limit { top: top.int() as u128, tick: tick.int() as u64 };
    let rejoins = matches!(window, L(l) if l[2].str() == "rejoins");
    let window = match window {
        L(l) => Window { time: l[0].rat(), beats: l[1].rat() },
        w => Window { time: w.rat(), ..Window::KEPT },
    };
    let s = Session::new(Rat::from(20), Rat::from(20), window, limit).unwrap();
    let s = if rejoins { s.rejoining() } else { s };
    let mut t = Tempos::of(s, threads, &[NAMES[..OUTSIDE].to_vec()]);
    t.counted = case[0].str() != "ahead";
    for op in ops.list() {
        let op = op.list();
        match op[0].str() {
            "deliver" => t.deliver(0, &op[1..]),
            "trim" => t.s.trim(),
            "kill" => {
                let id = by_path(t.s.sched(), &op[1]);
                let th = t.s.kill(id).unwrap();
                if let Some(code) = t.code.get(&id) {
                    t.done.insert(th.path.clone(), killed(&th.path, &code.1));
                }
            }
            "run" => t.run_all(op[1].rat()),
            other => panic!("{other}"),
        }
    }
    let ends = t.seen(ends);
    (t.finish(&NAMES), want(&ends, entries))
}

#[test]
fn beats_and_tempos() {
    each("tempo", 1900, tempo);
}

/// Sleeps of less than nothing, and any schedule-ahead, held exactly or in very little.
#[test]
fn behind_and_ahead() {
    each("ahead", 2800, tempo);
}

#[test]
fn threads_that_die_on_link() {
    each("dying-tempo", 1400, tempo);
}

/// The same, holding so little that most numbers are rounded.
#[test]
fn beats_and_tempos_rounded() {
    each("rounding", 1400, tempo);
}

/// `link`, with a DAW's shift changing by anything at any moment, held exactly or in very little.
#[test]
fn links_and_bars() {
    each("link", 1900, tempo);
}

/// A DAW that changes tempo, jumps and slips. Here Rust works out from its word what that comes to.
#[test]
fn what_a_daw_says() {
    each("daw", 1000, |case| {
        let [_, soon, threads, told, ends, entries] = case else { panic!() };
        let mut t = Tempos::new(Window { time: Rat::from(1000), ..Window::KEPT }, Limit::KEPT, threads, &[NAMES[2..7].to_vec()]);
        for d in told.list() {
            let at = d.list()[0].rat();
            t.run_all(at);
            let line = tline(&d.list()[1]);
            t.s.leads(t.from[0], Timeline::LINK, at, line, soon.rat()).unwrap();
            match d.list()[2].str() {
                "start" => t.s.plays(t.from[0], Timeline::LINK, at, Some(line)).unwrap(),
                "stop" => t.s.plays(t.from[0], Timeline::LINK, at, None).unwrap(),
                _ => {}
            }
        }
        t.run_all(Rat::from(4000));
        (t.finish(&NAMES), want(ends, entries))
    });
}

/// A MIDI clock that says what a DAW does is followed in just the way that the DAW is.
#[test]
fn a_clock_is_as_a_daw_by_another_name() {
    fn renamed(i: &S) -> S {
        let L(l) = i else { return i.clone() };
        let word = |w: &str| A(w.into());
        L(match l.first().map(|w| w.to_string()).as_deref() {
            Some("use-link") => vec![word("follow"), word("clock-1")],
            Some("link") => vec![word("meet"), word("clock-1"), l[1].clone(), l[2].clone()],
            Some("link-sync") => vec![word("meet-sync"), word("clock-1"), l[1].clone(), l[2].clone()],
            _ => l.iter().map(renamed).collect(),
        })
    }
    let mut told_of = 0;
    each("daw", 1000, |case| {
        let [_, soon, threads, told, ..] = case else { panic!() };
        // code can only change Link's tempo. And all begin on Link
        let begins = |th: &S| {
            let rest = th.list().iter().filter(|i| !matches!(i.list()[0].str(), "set-tempo")).cloned();
            L([L(vec![A("use-link".into())])].into_iter().chain(rest).collect())
        };
        let threads = L(threads.list().iter().map(begins).collect());
        told_of += told.list().len();
        let run = |threads: &S, on: usize| {
            let mut t = Tempos::new(Window { time: Rat::from(1000), ..Window::KEPT }, Limit::KEPT, threads, &[vec![]]);
            t.s.tells(t.from[0], t.clocks[on]).unwrap();
            for d in told.list() {
                let at = d.list()[0].rat();
                t.run_all(at);
                let line = tline(&d.list()[1]);
                t.s.leads(t.from[0], t.clocks[on], at, line, soon.rat()).unwrap();
                match d.list()[2].str() {
                    "start" => t.s.plays(t.from[0], t.clocks[on], at, Some(line)).unwrap(),
                    "stop" => t.s.plays(t.from[0], t.clocks[on], at, None).unwrap(),
                    _ => {}
                }
            }
            t.run_all(Rat::from(4000));
            t.finish(&NAMES)
        };
        (run(&renamed(&threads), 1).replace("/clock/1/", "/link/").replace("clock-1", "link"), run(&threads, 0))
    });
    assert!(told_of > 1000, "{told_of}");
}

/// Five sources, each sending and promising at its own pace, often for times that have been run already. After each run
/// the next thread must be due when the model says: later if it went too far, sooner if it waited when it didn't need to.
#[test]
fn promises() {
    let (held, waits, _) = run_promises("promises");
    println!("{held} runs stopped for a promise, {waits} of them partway through a turn");
    assert!(held > 10_000 && waits > 500, "{held} {waits}");
}

/// And threads are killed along the way, asleep or waiting. Nobody waits for them any more, so what is due next has to match
/// here too.
#[test]
fn promises_with_threads_killed() {
    let (held, _, kills) = run_promises("promises-killed");
    assert!(held > 10_000 && kills > 1_500, "{held} {kills}");
}

/// Runs stopped for a promise, those partway through a turn, and threads killed.
fn run_promises(kind: &str) -> (usize, usize, usize) {
    let (mut waits, mut held, mut kills, mut untold) = (0, 0, 0, 0);
    each(kind, 900, |case| {
        let [_, window, threads, writes, ops, due, ends, entries] = case else { panic!() };
        let writes: Vec<_> = writes.list().iter().map(|w| w.list().iter().map(|a| a.str()).collect()).collect();
        let mut t = Tempos::new(Window { time: window.rat(), ..Window::KEPT }, Limit::KEPT, threads, &writes);
        let mut dues = vec![];
        for op in ops.list() {
            let op = op.list();
            match op[0].str() {
                "deliver" => t.deliver(op[1].int() as usize, &op[2..]),
                "promise" => t.s.promise(t.from[op[1].int() as usize], op[2].rat()).unwrap(),
                "kill" => {
                    let id = by_path(t.s.sched(), &op[1]);
                    let th = t.s.kill(id).unwrap();
                    let mut did = t.code[&id].1.clone();
                    // Something can have woken it, and the host not been told yet, for want of the beat it woke on. The
                    // model has that as heard.
                    let its = ends.list().iter().find(|e| e.list()[0].to_string() == path(&th.path)).unwrap();
                    if let Some(last) = its.list()[2].list().get(did.len()) {
                        assert!(last.list()[0].str() == "cued" && last.list()[1].rat() == th.time, "{last}");
                        did.push(last.to_string());
                        untold += 1;
                    }
                    t.done.insert(th.path.clone(), killed(&th.path, &did));
                    kills += 1;
                }
                "trim" => {
                    assert_eq!(op[1].rat(), t.s.sched().reached() - window.rat());
                    t.s.trim();
                }
                "run" => {
                    let up_to = op[1].rat();
                    t.run(up_to);
                    let next = t.s.sched().next_due();
                    let short = next.is_some_and(|d| d < up_to);
                    assert_eq!(t.s.sched().waiting_for().is_some() && short, short);
                    held += short as usize;
                    dues.push(next.map_or("-".into(), |d| d.to_string()));
                }
                other => panic!("{other}"),
            }
        }
        waits += t.waits;
        (format!("({}) {}", dues.join(" "), t.finish(&NAMES)), format!("{due} {}", want(ends, entries)))
    });
    assert!(untold < 20, "{untold}");
    (held, waits, kills)
}

#[test]
fn numbers() {
    each("numbers", 4000, |case| {
        let [_, top, tick, a, b, c, p, along, over, ab, near, a_near, whole, halves, nearest] = case else { panic!() };
        let limit = Limit { top: top.int() as u128, tick: tick.int() as u64 };
        let (x, y, z, q) = (a.rat(), b.rat(), c.rat(), p.rat());
        let cmp = |a: Rat, b: Rat| ["<", "=", ">"][(a.cmp(&b) as i8 + 1) as usize];
        let float = whole.int() as f64 / 2f64.powi(halves.int() as i32);
        let got = [
            Rat::along(x, y, z, q, limit).to_string(),
            Rat::along_over(x, y, z, q, limit).to_string(),
            cmp(x, y).into(),
            cmp(x, near.rat()).into(),
            Rat::from_f64(float).unwrap().to_string(),
        ];
        let want = [along, over, ab, a_near, nearest].map(|s| s.to_string());
        (got.join(" "), want.join(" "))
    });
}
