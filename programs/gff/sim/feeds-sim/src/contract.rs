//! THE CONTRACTS: Labelled Overlay, Feeds and the three that extend it (Resilient Feeds, Backchannel Feeds and Short
//! Feeds), for one feed, its author's.  Every act is read from the contract's printed schemas, the cascade record's
//! `full-schemas.txt` and `NAME.glp` (`cascade/NAME/` in this repository, or `--contracts DIR` / `GFF_CONTRACTS`),
//! compiled by the Mesh Feeds core's loader (`mesh_core::contract::load_with`), as the core reads Mesh Feeds.  No
//! act is written here: an act is tried by checking every atom of its schema against the state and, if all hold,
//! applying its effects.
//!
//! Each act is taken from the record of the contract that defines it, and `init` checks that every contract
//! extending it prints the same schema: Labeled point friend and Labeled unpoint (Labelled Overlay:1, :3),
//! Introduce (Knowledge:3), Deliver (Feeds:2), Redundant point (Resilient Feeds:1, its parameter d set per design),
//! Back forward (Backchannel Feeds:1) and Shorten (Short Feeds:1).
//!
//! The state the schemas read (`View`):
//!   person(x), identity(x)   every agent;
//!   friend(x, y)             the social graph;
//!   knows(x, y)              friends, or y introduced to x (the store's `knows`);
//!   pointer(x, y, w)         for w the author, the store's `pointer` (x has an author-pointer to y); for any other
//!                            w, x's friend pointer to her friend w (Labelled Overlay:4, Befriend), w = y.  The
//!                            author's friends hold their friend pointer to the author in the store from the start
//!                            (persons.rs), so that Labeled unpoint can remove it as its schema allows;
//!   pointed(y, x, w)         the store's `pointed` at x (x has pointed to y with an author-pointer);
//!   unpointed(y, x, w)       the store's `dropped` at x;
//!   item, item_from, delivered, received_back, forwarded_item: the post's own state, in delivery.rs.  Deliver and
//!                            Back forward are checked there: `static_guard` checks every other atom of their
//!                            schemas once per pointer, and the delivery keeps the rest (one copy per sender and
//!                            receiver, refused when the receiver holds the item).  `PostAtoms` holds these atoms
//!                            for one item, and `post_check` and `post_attempt` check every atom of the two schemas
//!                            against it: tests/delivery.rs replays a delivery through them.
//! `refused(c)` at a is the persons' memory of an introduction a declined, not the contract's.
//! A predicate the schemas use and this list lacks stops the run with a message.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::OnceLock;

use crate::args;
use crate::graph::Friends;
use crate::store::Store;
use crate::tally::Outcome;
use mesh_core::schema::{tup_of, Arg, Atom, Bind, Schema, Tup, MAXV, NONE, PAD};

pub const POINTER: u16 = 0;
pub const KNOWS: u16 = 1;
pub const REFUSED: u16 = 2;
pub const POINTED: u16 = 3;
pub const DROPPED: u16 = 4;
pub const PREDS: &[&str] = &["pointer", "knows", "refused", "pointed", "dropped"];

pub const POINT_FRIEND: usize = 0;
pub const REDUNDANT: usize = 1;
pub const SHORTEN: usize = 2;
pub const INTRODUCE: usize = 3;
pub const ACTS: &[&str] = &["Labeled point friend", "Redundant point", "Shorten", "Introduce"];
/// The scenarios' acts (scenarios.rs): the four above, Labeled unpoint, and a follower who stops taking part.
pub const UNPOINT: usize = 4;
pub const STOP: usize = 5;
pub const SCEN_ACTS: &[&str] =
    &["Labeled point friend", "Redundant point", "Shorten", "Introduce", "Labeled unpoint", "Stops taking part"];

/// The contracts' records: `cascade/` of this repository.
pub const RECORDS: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../../../../cascade");

#[derive(Clone, Copy, PartialEq, Debug)]
enum Kind {
    Person,
    Friend,
    Knows,
    Pointer,
    Pointed,
    Unpointed,
    /// the post's state, kept by delivery.rs; read here only from a `PostAtoms` (tests/delivery.rs)
    Item,
    ItemFrom,
    Delivered,
    ReceivedBack,
    ForwardedItem,
}

impl Kind {
    fn is_post(self) -> bool {
        matches!(self, Kind::Item | Kind::ItemFrom | Kind::Delivered | Kind::ReceivedBack | Kind::ForwardedItem)
    }
}

fn kind_of(p: &str) -> Option<Kind> {
    Some(match p {
        "person" | "identity" => Kind::Person,
        "friend" => Kind::Friend,
        "knows" => Kind::Knows,
        "pointer" => Kind::Pointer,
        "pointed" => Kind::Pointed,
        "unpointed" => Kind::Unpointed,
        "item" => Kind::Item,
        "item_from" => Kind::ItemFrom,
        "delivered" => Kind::Delivered,
        "received_back" => Kind::ReceivedBack,
        "forwarded_item" => Kind::ForwardedItem,
        _ => return None,
    })
}

/// One act, compiled from a record: its schema, the kind of each of the record's predicates, and for each atom of
/// each part the text that names it when it fails.
pub struct Act {
    pub sc: Schema,
    kinds: Vec<Kind>,
    labels: Vec<Vec<&'static str>>,
    /// the schema's text, to compare with the records that extend the contract
    text: String,
}

fn label(sc: &Schema, a: &Atom, preds: &[String]) -> String {
    let mut args = vec![sc.vars[a.first].clone()];
    for (j, r) in a.rest.iter().enumerate() {
        let s = match *r {
            Arg::Var(i) => sc.vars[i as usize].clone(),
            Arg::Const(c) => c.to_string(),
            Arg::Wild => match a.count {
                Some((ci, op, k)) if ci == j => format!("{}{}", ["<", "<=", ">=", ">"][op as usize], k),
                _ => "_".into(),
            },
        };
        args.push(s);
    }
    format!("{}{}({})", if a.neg { "~" } else { "" }, preds[a.pred], args.join(","))
}

fn schema_line(record: &str, title: &str) -> String {
    let text = std::fs::read_to_string(format!("{}/full-schemas.txt", record)).unwrap_or_default();
    text.lines().find(|l| l.contains(&format!(" ■ {}: ", title)) && l.contains(" <- "))
        .map(|l| l.split_once(" ■ ").unwrap().1.to_string()).unwrap_or_default()
}

fn load_act(dir: &str, contract: &str, name: &str, title: &str, params: &[(&str, u32)]) -> Act {
    let record = format!("{}/{}", dir, contract);
    if !std::path::Path::new(&record).join("full-schemas.txt").is_file() {
        eprintln!("no cascade record at {}: give the records' directory by --contracts DIR or GFF_CONTRACTS", record);
        std::process::exit(2);
    }
    let (c, _) = mesh_core::contract::load_with(&record, 0, params);
    let sc = c.schemas.into_iter().find(|s| s.name == name)
        .unwrap_or_else(|| panic!("{}: no act {} in its schemas", record, name));
    let kinds: Vec<Kind> = c.preds.iter().map(|p| kind_of(p).unwrap_or(Kind::Person)).collect();
    for (_, atoms) in &sc.parts {
        for a in atoms {
            if kind_of(&c.preds[a.pred]).is_none() {
                eprintln!("{} ({}): the predicate {} is not modelled (contract.rs)", title, contract, c.preds[a.pred]);
                std::process::exit(2);
            }
        }
    }
    let labels = sc.parts.iter()
        .map(|(_, atoms)| atoms.iter().map(|a| &*Box::leak(label(&sc, a, &c.preds).into_boxed_str())).collect())
        .collect();
    Act { sc, kinds, labels, text: schema_line(&record, title) }
}

pub struct Contracts {
    pub dir: String,
    pub point_friend: Act,
    pub unpoint: Act,
    pub introduce: Act,
    pub deliver: Act,
    pub shorten: Act,
    pub back_forward: Act,
    /// Redundant point for each d from 2 to 8
    pub redundant: BTreeMap<usize, Act>,
}

impl Contracts {
    pub fn load(dir: &str) -> Contracts {
        let c = Contracts {
            dir: dir.to_string(),
            point_friend: load_act(dir, "Labelled-Overlay", "labeled_point_friend", "Labeled point friend", &[]),
            unpoint: load_act(dir, "Labelled-Overlay", "labeled_unpoint", "Labeled unpoint", &[]),
            introduce: load_act(dir, "Labelled-Overlay", "introduce", "Introduce", &[]),
            deliver: load_act(dir, "Feeds", "deliver", "Deliver", &[]),
            shorten: load_act(dir, "Short-Feeds", "shorten", "Shorten", &[]),
            back_forward: load_act(dir, "Backchannel-Feeds", "back_forward", "Back forward", &[]),
            redundant: (2..=8).map(|d| (d, load_act(dir, "Resilient-Feeds", "redundant_point", "Redundant point",
                                                     &[("D", d as u32)]))).collect(),
        };
        // an act inherited by a contract is printed the same in its record
        let same = |act: &Act, title: &str, ext: &[&str]| {
            for e in ext {
                let t = schema_line(&format!("{}/{}", dir, e), title);
                if t != act.text {
                    eprintln!("{}: {} differs from the contract defining it:\n  {}\n  {}", e, title, act.text, t);
                    std::process::exit(2);
                }
            }
        };
        let all = ["Feeds", "Resilient-Feeds", "Backchannel-Feeds", "Short-Feeds"];
        same(&c.point_friend, "Labeled point friend", &all);
        same(&c.unpoint, "Labeled unpoint", &all);
        same(&c.introduce, "Introduce", &all);
        same(&c.deliver, "Deliver", &all[1..]);
        same(&c.redundant[&2], "Redundant point", &["Backchannel-Feeds"]);
        c
    }

    pub fn redundant(&self, d: usize) -> &Act {
        self.redundant.get(&d).unwrap_or_else(|| panic!("Redundant point: d = {} is not loaded (2 to 8)", d))
    }
}

static CONTRACTS: OnceLock<Contracts> = OnceLock::new();

/// Loads the records once: `dir`, else GFF_CONTRACTS, else this repository's `cascade/`.
pub fn init(dir: Option<&str>) -> &'static Contracts {
    CONTRACTS.get_or_init(|| {
        let d = dir.map(|s| s.to_string())
            .or_else(|| std::env::var("GFF_CONTRACTS").ok().filter(|s| !s.is_empty()))
            .unwrap_or_else(|| RECORDS.to_string());
        Contracts::load(&d)
    })
}

pub fn contracts() -> &'static Contracts {
    init(None)
}

/// The item the post atoms speak of: one post of the author's feed.
pub const ITEM: u32 = 1;

/// The post's state as the schemas of Deliver and Back forward read it, for the one item `ITEM` of the author's
/// feed: item(x), item_from(x, y), delivered(y, x), received_back(x, y), forwarded_item(x, y).  delivery.rs keeps its
/// own state; this is for checking a delivery against the schemas (tests/delivery.rs).
#[derive(Default, Clone, Debug)]
pub struct PostAtoms {
    pub item: BTreeSet<u32>,
    pub item_from: BTreeSet<(u32, u32)>,
    pub delivered: BTreeSet<(u32, u32)>,
    pub received_back: BTreeSet<(u32, u32)>,
    pub forwarded_item: BTreeSet<(u32, u32)>,
}

impl PostAtoms {
    /// The author holds the item she posted (Feeds:1, Post).
    pub fn posted(author: u32) -> PostAtoms {
        let mut p = PostAtoms::default();
        p.item.insert(author);
        p
    }

    fn pairs(&self, k: Kind) -> &BTreeSet<(u32, u32)> {
        match k {
            Kind::ItemFrom => &self.item_from,
            Kind::Delivered => &self.delivered,
            Kind::ReceivedBack => &self.received_back,
            Kind::ForwardedItem => &self.forwarded_item,
            _ => unreachable!(),
        }
    }

    fn pairs_mut(&mut self, k: Kind) -> &mut BTreeSet<(u32, u32)> {
        match k {
            Kind::ItemFrom => &mut self.item_from,
            Kind::Delivered => &mut self.delivered,
            Kind::ReceivedBack => &mut self.received_back,
            Kind::ForwardedItem => &mut self.forwarded_item,
            _ => unreachable!(),
        }
    }
}

/// The state as the schemas read it (see the module's head); `post`, if given, the post's state.
pub struct View<'a, G: Friends + ?Sized> {
    pub st: &'a Store,
    pub g: &'a G,
    pub author: u32,
    pub post: Option<&'a PostAtoms>,
}

impl<'a, G: Friends + ?Sized> View<'a, G> {
    /// x's tuples of a predicate of kind k (the arguments after the first), for an atom that is not ground.
    fn tuples(&self, k: Kind, x: u32) -> Vec<Tup> {
        match k {
            Kind::Friend => self.g.of(x).iter().map(|&f| [f, PAD, PAD]).collect(),
            Kind::Knows => self.g.of(x).iter().map(|&f| [f, PAD, PAD])
                .chain(self.st.find(x, KNOWS).filter(|t| !self.g.has(x, t[0])).map(|t| [t[0], PAD, PAD])).collect(),
            Kind::Pointer => self.st.find(x, POINTER).map(|t| [t[0], self.author, PAD])
                .chain(self.g.of(x).iter().filter(|&&f| f != self.author).map(|&f| [f, f, PAD])).collect(),
            Kind::Item => match self.post {
                Some(p) if p.item.contains(&x) => vec![[ITEM, self.author, PAD]],
                _ => Vec::new(),
            },
            k if k.is_post() => match self.post {
                Some(p) => p.pairs(k).range((x, 0)..=(x, u32::MAX)).map(|&(_, y)| [ITEM, self.author, y]).collect(),
                None => panic!("the post's state is read in delivery.rs"),
            },
            _ => panic!("{:?}: read only when ground", k),
        }
    }

    fn has(&self, k: Kind, x: u32, t: &Tup) -> bool {
        match k {
            Kind::Person => true,
            Kind::Friend => x != t[0] && self.g.has(x, t[0]),
            Kind::Knows => x != t[0] && (self.g.has(x, t[0]) || self.st.has(x, KNOWS, args!(t[0]))),
            Kind::Pointer => {
                if t[1] == self.author {
                    self.st.has(x, POINTER, args!(t[0]))
                } else {
                    t[1] == t[0] && t[0] != x && self.g.has(x, t[0])
                }
            }
            // pointed(y, x, w) and unpointed(y, x, w) are kept at x
            Kind::Pointed => t[1] == self.author && self.st.has(t[0], POINTED, args!(x)),
            Kind::Unpointed => t[1] == self.author && self.st.has(t[0], DROPPED, args!(x)),
            k => {
                let p = self.post.expect("the post's state is read in delivery.rs");
                t[0] == ITEM && t[1] == self.author
                    && if k == Kind::Item { p.item.contains(&x) } else { p.pairs(k).contains(&(x, t[2])) }
            }
        }
    }

    /// Whether the atom holds under binding b; a variable it leaves unbound is read as "some".
    pub fn holds(&self, act: &Act, a: &Atom, b: &Bind) -> bool {
        let k = act.kinds[a.pred];
        let x = b[a.first];
        if let Some((ci, _, _)) = a.count {
            let cnt = self.tuples(k, x).iter().filter(|t| a.rest.iter().enumerate()
                .all(|(j, arg)| j == ci || matches!(arg, Arg::Wild) || t[j] == arg.val(b))).count();
            return a.holds_count(cnt as u32);
        }
        let ground = a.rest.iter().all(|r| !matches!(r, Arg::Wild) && r.val(b) != NONE);
        let r = if ground {
            self.has(k, x, &tup_of(&a.rest, b))
        } else {
            self.tuples(k, x).iter().any(|t| mesh_core::matching::match_tuple(&a.rest, t, b).is_some())
        };
        r != a.neg
    }
}

/// The binding of an act's roles by name; a role not named is left unbound ("some").
fn bind(act: &Act, roles: &[(&str, u32)]) -> Bind {
    let mut b = [NONE; MAXV];
    for (r, v) in roles {
        b[act.sc.need_var(r)] = *v;
    }
    b
}

/// The first atom of the act's parts that does not hold, skipping the post's state when `statics` is set.
fn first_failing<G: Friends + ?Sized>(act: &Act, v: &View<G>, b: &Bind, statics: bool) -> Option<&'static str> {
    if !mesh_core::matching::distinct_ok(&act.sc, b) {
        return Some("two roles one person");
    }
    for (pi, (_, atoms)) in act.sc.parts.iter().enumerate() {
        for (ai, a) in atoms.iter().enumerate() {
            if statics && act.kinds[a.pred].is_post() {
                continue;
            }
            if !v.holds(act, a, b) {
                return Some(act.labels[pi][ai]);
            }
        }
    }
    None
}

fn apply(act: &Act, st: &mut Store, author: u32, b: &Bind, a: &Atom, add: bool) {
    let t = tup_of(&a.rest, b);
    let x = b[a.first];
    match act.kinds[a.pred] {
        Kind::Pointer => {
            assert!(t[1] == author, "{}: a pointer not labelled by the author", act.sc.name);
            if add { st.add(x, POINTER, args!(t[0])); } else { st.remove(x, POINTER, args!(t[0])); }
        }
        Kind::Knows => {
            if add { st.add(x, KNOWS, args!(t[0])); } else { st.remove(x, KNOWS, args!(t[0])); }
        }
        Kind::Pointed => {
            if add { st.add(t[0], POINTED, args!(x)); } else { st.remove(t[0], POINTED, args!(x)); }
        }
        Kind::Unpointed => {
            if add { st.add(t[0], DROPPED, args!(x)); } else { st.remove(t[0], DROPPED, args!(x)); }
        }
        k => panic!("{}: an effect on {:?} is not modelled", act.sc.name, k),
    }
}

/// Tries the act with its roles bound: every atom of its schema is checked against the state; if all hold its
/// effects are applied, removals first.  The error names the first atom that failed.
pub fn attempt<G: Friends + ?Sized>(act: &Act, st: &mut Store, g: &G, author: u32, roles: &[(&str, u32)]) -> Outcome {
    let b = bind(act, roles);
    if let Some(why) = first_failing(act, &View { st, g, author, post: None }, &b, false) {
        return Err(why);
    }
    for a in &act.sc.removes {
        apply(act, st, author, &b, a, false);
    }
    for a in &act.sc.adds {
        apply(act, st, author, &b, a, true);
    }
    Ok(())
}

/// Deliver's or Back forward's atoms other than the post's state, with these roles: whether they hold.
pub fn static_guard<G: Friends + ?Sized>(act: &Act, st: &Store, g: &G, author: u32, roles: &[(&str, u32)]) -> bool {
    first_failing(act, &View { st, g, author, post: None }, &bind(act, roles), true).is_none()
}

/// Deliver or Back forward with these roles ("Item" bound to `ITEM`), every atom of its schema checked, the post's
/// among them, against the store and `post`: Ok if all hold, else the first that failed.  Changes nothing.
pub fn post_check<G: Friends + ?Sized>(act: &Act, st: &Store, g: &G, author: u32, post: &PostAtoms,
                                       roles: &[(&str, u32)]) -> Outcome {
    let mut r = roles.to_vec();
    r.push(("Item", ITEM));
    match first_failing(act, &View { st, g, author, post: Some(post) }, &bind(act, &r), false) {
        Some(why) => Err(why),
        None => Ok(()),
    }
}

/// `post_check`, and if it holds the act's effects on the post's state applied to `post` (Deliver and Back forward
/// change nothing else).
pub fn post_attempt<G: Friends + ?Sized>(act: &Act, st: &Store, g: &G, author: u32, post: &mut PostAtoms,
                                         roles: &[(&str, u32)]) -> Outcome {
    post_check(act, st, g, author, post, roles)?;
    let mut r = roles.to_vec();
    r.push(("Item", ITEM));
    let b = bind(act, &r);
    assert!(act.sc.removes.is_empty(), "{}: removes nothing from the post's state", act.sc.name);
    for a in &act.sc.adds {
        let k = act.kinds[a.pred];
        assert!(k.is_post(), "{}: an effect on {:?} is not the post's", act.sc.name, k);
        let t = tup_of(&a.rest, &b);
        assert!(t[0] == ITEM && t[1] == author);
        let x = b[a.first];
        if k == Kind::Item {
            post.item.insert(x);
        } else {
            post.pairs_mut(k).insert((x, t[2]));
        }
    }
    Ok(())
}

/// a has an author-pointer (her friend pointer to the author, if she is the author's friend, among them).
pub fn has_pointer(st: &Store, a: u32) -> bool {
    st.count_at(a, POINTER) > 0
}

/// Labelled Overlay:1, Labeled point friend: Alice (a) adds an author-pointer to her friend Bob (b).
pub fn point_friend<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, a: u32, b: u32) -> Outcome {
    attempt(&contracts().point_friend, st, g, author, &[("Alice", a), ("Bob", b), ("Dave", author)])
}

/// Resilient Feeds:1, Redundant point: Alice (a) adds a redundant author-pointer to Bob (b).
pub fn redundant_point<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, d: usize, a: u32, b: u32) -> Outcome {
    attempt(contracts().redundant(d), st, g, author, &[("Alice", a), ("Bob", b), ("Carol", author)])
}

/// Labelled Overlay:3, Labeled unpoint: Alice (a) removes her author-pointer to Carol (c).
pub fn unpoint<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, a: u32, c: u32) -> Outcome {
    attempt(&contracts().unpoint, st, g, author, &[("Alice", a), ("Carol", c), ("Dave", author)])
}

/// Knowledge:3, Introduce: `by` (Alice) introduces y (Carol) to x (Bob), who comes to know y, with x's consent
/// (given or refused by the persons; a refusal is the persons' memory, `refused`).
pub fn introduce<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, by: u32, x: u32, y: u32, consent: bool)
    -> Outcome {
    if !consent {
        st.add(x, REFUSED, args!(y));
        return Err("no consent");
    }
    attempt(&contracts().introduce, st, g, author, &[("Alice", by), ("Bob", x), ("Carol", y)])
}

/// Short Feeds:1, Shorten: Alice (a) replaces her author-pointer to Bob (b) by one to Carol (c).
pub fn shorten<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, a: u32, b: u32, c: u32) -> Outcome {
    attempt(&contracts().shorten, st, g, author, &[("Alice", a), ("Bob", b), ("Carol", c), ("Dave", author)])
}

/// Alice and Carol know each other.
pub fn know_each_other<G: Friends + ?Sized>(st: &Store, g: &G, a: u32, c: u32) -> bool {
    g.has(a, c) || (st.has(a, KNOWS, args!(c)) && st.has(c, KNOWS, args!(a)))
}

/// The invariants, checked in debug builds after acts: at most `max_pointers` author-pointers, each to a friend or
/// to someone known both ways.
pub fn invariant<G: Friends + ?Sized>(st: &Store, g: &G, a: u32, max_pointers: usize) -> bool {
    st.count_at(a, POINTER) <= max_pointers && st.find(a, POINTER).all(|x| know_each_other(st, g, a, x[0]))
}
