//! A contract's acts read from its cascade record (16.12.2026), in place of mesh_core.py's write_input: the roles of
//! each act from the record's printed `.glp` (`sas(name, [roles])`), and the schemas from `full-schemas.txt`, compiled
//! as mesh_acts.py's `load_schemas` and the lean copy's `Atom` and `Schema` compile them, and numbered as
//! `write_input` numbers predicates and names, so that a run started here is the run the driver would start.

use crate::schema::{Arg, Atom, Names, Schema, KEYV, MAXV, STR_BASE};

pub struct Compiled {
    pub preds: Vec<String>,
    pub names: Names,
    pub schemas: Vec<Schema>,
}

/// One argument: `_`, a variable (capitalised) or a constant (a number or a name).
#[derive(Clone)]
enum Spec {
    Wild,
    Var(String),
    Num(u32),
    Name(String),
}

fn spec(a: &str) -> Spec {
    if a == "_" {
        Spec::Wild
    } else if a.chars().next().map_or(false, |c| c.is_uppercase()) {
        Spec::Var(a.to_string())
    } else if !a.is_empty() && a.chars().all(|c| c.is_ascii_digit()) {
        Spec::Num(a.parse().unwrap())
    } else {
        Spec::Name(a.to_string())
    }
}

#[derive(Clone)]
struct PAtom {
    pred: String,
    neg: bool,
    args: Vec<String>,
    /// (place among all arguments, op 0 < 1 <= 2 >= 3 >, bound)
    count: Option<(usize, u8, u32)>,
}

fn count_of(a: &str) -> Option<(u8, u32)> {
    for (op, i) in [("<=", 1u8), (">=", 2), ("<", 0), (">", 3)] {
        if let Some(r) = a.strip_prefix(op) {
            if !r.is_empty() && r.chars().all(|c| c.is_ascii_digit()) {
                return Some((i, r.parse().unwrap()));
            }
        }
    }
    None
}

fn patom(text: &str) -> PAtom {
    let neg = text.starts_with('~');
    let t = text.trim_start_matches('~');
    let open = t.find('(').expect("an atom");
    let pred = t[..open].to_string();
    let inner = &t[open + 1..t.len() - 1];
    let args: Vec<String> = inner.split(',').map(|a| a.trim().to_string()).collect();
    let mut count = None;
    for (i, a) in args.iter().enumerate() {
        if let Some((op, k)) = count_of(a) {
            count = Some((i, op, k));
        }
    }
    PAtom { pred, neg, args, count }
}

/// re.findall(r'~?\w+\([^)]*\)', s)
fn atoms_in(s: &str) -> Vec<String> {
    let b = s.as_bytes();
    let w = |c: u8| c.is_ascii_alphanumeric() || c == b'_';
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        let start = i;
        let mut j = i;
        if b[j] == b'~' {
            j += 1;
        }
        let ws = j;
        while j < b.len() && w(b[j]) {
            j += 1;
        }
        if j > ws && j < b.len() && b[j] == b'(' {
            if let Some(k) = s[j..].find(')') {
                out.push(s[start..j + k + 1].to_string());
                i = j + k + 1;
                continue;
            }
        }
        i += 1;
    }
    out
}

/// The roles of every act, from the record's `.glp`: sas('?name'?, [ 'Alice', one('Bob', 'x'), ... ]
fn roles_of(glp: &str) -> Vec<(String, Vec<String>)> {
    let mut out = Vec::new();
    let mut rest = glp;
    while let Some(p) = rest.find("sas(") {
        rest = &rest[p + 4..];
        let r = rest.trim_start_matches('\'');
        let name: String = r.chars().take_while(|c| c.is_ascii_lowercase() || *c == '_').collect();
        let r2 = r[name.len()..].trim_start_matches('\'');
        let Some(r3) = r2.strip_prefix(',') else { continue };
        let r3 = r3.trim_start_matches(' ');
        let Some(body) = r3.strip_prefix('[') else { continue };
        let Some(end) = body.find(']') else { continue };
        let inner = &body[..end];
        let mut rs = Vec::new();
        let ib = inner.as_bytes();
        let w = |c: u8| c.is_ascii_alphanumeric() || c == b'_';
        let mut i = 0;
        while i < ib.len() {
            if inner[i..].starts_with("one('") {
                let s = i + 5;
                let mut j = s;
                while j < ib.len() && w(ib[j]) {
                    j += 1;
                }
                if j > s && inner[j..].starts_with('\'') {
                    let close = inner[j..].find(')').map(|k| j + k + 1).unwrap_or(ib.len());
                    rs.push(inner[s..j].to_string());
                    i = close;
                    continue;
                }
            }
            if ib[i] == b'\'' {
                let s = i + 1;
                let mut j = s;
                while j < ib.len() && w(ib[j]) {
                    j += 1;
                }
                if j > s && j < ib.len() && ib[j] == b'\'' {
                    rs.push(inner[s..j].to_string());
                    i = j + 1;
                    continue;
                }
            }
            i += 1;
        }
        out.push((name, rs));
    }
    out
}

struct PSchema {
    name: String,
    roles: Vec<String>,
    removes: Vec<PAtom>,
    adds: Vec<PAtom>,
    guarded: bool,
    parts: Vec<(String, Vec<PAtom>)>,
    init: String,
    participants: Vec<String>,
    binders: Vec<PAtom>,
    checks: Vec<PAtom>,
    vars: Vec<String>,
    apart: Vec<(String, String)>,
}

fn pschema(name: String, roles: Vec<String>, effects: &[String], conds: &[String], guarded: bool,
           possibly: &[(String, String)]) -> PSchema {
    let removes: Vec<PAtom> = effects.iter().filter(|e| e.starts_with('~')).map(|e| patom(&e[1..])).collect();
    let adds: Vec<PAtom> = effects.iter().filter(|e| !e.starts_with('~')).map(|e| patom(e)).collect();
    let mut parts: Vec<(String, Vec<PAtom>)> = Vec::new();
    for c in conds {
        let a = patom(c);
        let r = a.args[0].clone();
        match parts.iter_mut().find(|(x, _)| *x == r) {
            Some((_, v)) => v.push(a),
            None => parts.push((r, vec![a])),
        }
    }
    let init = roles[0].clone();
    let touched: Vec<String> = removes.iter().chain(adds.iter()).map(|a| a.args[0].clone())
        .chain(parts.iter().map(|(r, _)| r.clone())).collect();
    let participants: Vec<String> = roles[1..].iter().filter(|r| touched.contains(r)).cloned().collect();
    // Python's defaultdict: reading the opener's part adds an empty one when the clauses give it none
    if !parts.iter().any(|(r, _)| *r == init) {
        parts.push((init.clone(), Vec::new()));
    }
    let own: Vec<PAtom> = parts.iter().find(|(r, _)| *r == init).map(|(_, v)| v.clone()).unwrap_or_default();
    let first = ["link_request", "walk_request", "item", "follows", "left"];
    let mut binders: Vec<PAtom> = own.iter().filter(|a| !a.neg && a.count.is_none()).cloned().collect();
    binders.sort_by_key(|a| !first.contains(&a.pred.as_str()));     // a stable sort, as Python's
    let checks: Vec<PAtom> = own.iter().filter(|a| a.neg || a.count.is_some()).cloned().collect();
    let mut vars: Vec<String> = Vec::new();
    for a in conds.iter().chain(effects.iter()) {
        for x in patom(a).args {
            if x.chars().next().map_or(false, |c| c.is_uppercase()) && !vars.contains(&x) {
                vars.push(x);
            }
        }
    }
    let mut apart = Vec::new();
    for (i, r) in roles.iter().enumerate() {
        for r2 in &roles[..i] {
            let p = possibly.iter().any(|(a, b)| (a == r && b == r2) || (a == r2 && b == r));
            if !p {
                apart.push((r.clone(), r2.clone()));
            }
        }
    }
    PSchema { name, roles, removes, adds, guarded, parts, init, participants, binders, checks, vars, apart }
}

/// The record's acts, compiled and numbered.  `items`: the names of the posts a generated run makes (item1, ...),
/// registered after the schemas' own names, as write_input registers them.
pub fn load(record: &str, items: usize) -> (Compiled, Vec<u32>) {
    load_with(record, items, &[])
}

/// `load`, with each of the contract's parameters (`d > 1 is an integer`, printed as the bound of a count, as in
/// `pointer(Alice,<D,Carol)`) given a value: `params` maps a parameter's name to it.
pub fn load_with(record: &str, items: usize, params: &[(&str, u32)]) -> (Compiled, Vec<u32>) {
    let glp_name = std::fs::read_dir(record).unwrap_or_else(|e| panic!("{}: {}", record, e))
        .filter_map(|e| e.ok()).map(|e| e.file_name().to_string_lossy().to_string())
        .filter(|f| f.ends_with(".glp") && f != "platform.glp" && f != "interface.glp")
        .min().unwrap_or_else(|| panic!("{}: no .glp", record));
    let glp = std::fs::read_to_string(format!("{}/{}", record, glp_name)).unwrap();
    let roles = roles_of(&glp);
    let mut text = std::fs::read_to_string(format!("{}/full-schemas.txt", record))
        .unwrap_or_else(|e| panic!("{}/full-schemas.txt: {}", record, e));
    for (name, v) in params {
        for op in ["<=", ">=", "<", ">"] {
            for end in [",", ")"] {
                text = text.replace(&format!("{}{}{}", op, name, end), &format!("{}{}{}", op, v, end));
            }
        }
    }
    let mut ps: Vec<PSchema> = Vec::new();
    for line in text.lines() {
        // ^(.+?) ■ ([^:|]+): (.*)$
        let Some(p) = line.find(" ■ ") else { continue };
        if p == 0 {
            continue;
        }
        let after = &line[p + " ■ ".len()..];
        let Some(c) = after.find(':') else { continue };
        let nm = &after[..c];
        if nm.contains('|') || nm.is_empty() || !after[c..].starts_with(": ") {
            continue;
        }
        let rest = &after[c + 2..];
        if !rest.contains(" <- ") {
            continue;
        }
        let name = nm.trim().to_lowercase().replace(' ', "_");
        let body = rest.trim_end_matches('.');
        let (eff, cond) = body.split_once(" <- ").unwrap();
        let (conds_s, guarded_s, possibly_s) = {
            let (head, poss) = match cond.find(" possibly ") {
                Some(k) => (&cond[..k], Some(&cond[k + " possibly ".len()..])),
                None => (cond, None),
            };
            match head.find(" guarded by ") {
                Some(k) => (&head[..k], Some(&head[k + " guarded by ".len()..]), poss),
                None => (head, None, poss),
            }
        };
        let conds = atoms_in(conds_s);
        let effects = atoms_in(eff);
        let guarded = guarded_s.map_or(false, |g| !g.trim().is_empty());
        let possibly: Vec<(String, String)> = possibly_s.map(|p| p.split(',').filter_map(|x| {
            let (a, b) = x.trim().split_once('=')?;
            Some((a.to_string(), b.to_string()))
        }).collect()).unwrap_or_default();
        let rs = roles.iter().find(|(n, _)| *n == name).map(|(_, r)| r.clone())
            .unwrap_or_else(|| panic!("{}: no roles in the .glp", name));
        ps.push(pschema(name, rs, &effects, &conds, guarded, &possibly));
    }
    // never(): a refusal that can never be lifted (the lean model's Platform.never)
    let removable: Vec<String> = ps.iter().flat_map(|s| s.removes.iter().map(|a| a.pred.clone())).collect();
    let mut addable: Vec<String> = ps.iter().flat_map(|s| s.adds.iter().map(|a| a.pred.clone())).collect();
    addable.extend(["knows", "friend", "pointer"].iter().map(|s| s.to_string()));
    let never = |a: &PAtom| {
        if a.count.is_some() {
            !removable.contains(&a.pred) && !addable.contains(&a.pred)
        } else if a.neg {
            !removable.contains(&a.pred)
        } else {
            !addable.contains(&a.pred)
        }
    };
    let mut preds: Vec<String> = ["knows", "friend", "pointer", "item_from", "follows"].iter().map(|s| s.to_string()).collect();
    let mut names = Names { names: Vec::new() };
    let mut schemas = Vec::new();
    for s in &ps {
        let vi = |v: &str| s.vars.iter().position(|x| x == v);
        let conv = |a: &PAtom, preds: &mut Vec<String>, names: &mut Names| -> Atom {
            let pred = match preds.iter().position(|p| *p == a.pred) {
                Some(i) => i,
                None => {
                    preds.push(a.pred.clone());
                    preds.len() - 1
                }
            };
            let ci = a.count.map(|(i, _, _)| i as isize - 1).unwrap_or(-1);
            let rest: Vec<Arg> = a.args[1..].iter().enumerate().map(|(j, x)| {
                if j as isize == ci {
                    return Arg::Wild;
                }
                match spec(x) {
                    Spec::Wild => Arg::Wild,
                    Spec::Var(v) => Arg::Var(vi(&v).unwrap() as u8),
                    Spec::Num(k) => {
                        assert!(k < STR_BASE);
                        Arg::Const(k)
                    }
                    Spec::Name(nm) => Arg::Const(names.id(&nm)),
                }
            }).collect();
            assert!(rest.len() <= 3, "an atom with more than four arguments");
            let ground = rest.iter().all(|r| !matches!(r, Arg::Wild));
            let count = a.count.map(|(i, op, k)| (i - 1, op, k));
            Atom { pred, neg: a.neg, first: vi(&a.args[0]).expect("the first argument a variable"), rest, count, ground,
                   never: never(a) }
        };
        for r in std::iter::once(&s.init).chain(s.participants.iter()).chain(s.parts.iter().map(|(r, _)| r)) {
            assert!(vi(r).is_some(), "{}: role {} is not a variable", s.name, r);
        }
        assert!(s.vars.len() <= MAXV);
        assert!(s.guarded || s.vars.len() <= KEYV, "{}: an act no one wills with more than {} variables", s.name, KEYV);
        // write_input's order: the parts first (computed before the line), then removes, adds, binders, checks
        let parts: Vec<(usize, Vec<Atom>)> = s.parts.iter()
            .map(|(r, xs)| (vi(r).unwrap(), xs.iter().map(|a| conv(a, &mut preds, &mut names)).collect())).collect();
        let removes = s.removes.iter().map(|a| conv(a, &mut preds, &mut names)).collect();
        let adds = s.adds.iter().map(|a| conv(a, &mut preds, &mut names)).collect();
        let binders = s.binders.iter().map(|a| conv(a, &mut preds, &mut names)).collect();
        let checks = s.checks.iter().map(|a| conv(a, &mut preds, &mut names)).collect();
        let init = vi(&s.init).unwrap();
        let mut own_preds = 0u64;
        for (r, atoms) in &parts {
            if *r == init {
                for a in atoms {
                    own_preds |= 1 << a.pred;
                }
            }
        }
        schemas.push(Schema {
            name: s.name.clone(),
            guarded: s.guarded,
            vars: s.vars.clone(),
            init,
            participants: s.participants.iter().map(|r| vi(r).unwrap()).collect(),
            item_var: vi("Item"),
            alice_var: vi("Alice"),
            tell_vars: s.roles.iter().filter(|r| *r != "Alice" && *r != "Dave").filter_map(|r| vi(r)).collect(),
            apart: s.apart.iter().filter_map(|(a, b)| Some((vi(a)?, vi(b)?))).collect(),
            removes, adds, binders, checks, parts, own_preds,
        });
    }
    assert!(preds.len() < 64, "more than 63 predicates");
    let ids: Vec<u32> = (1..=items).map(|i| names.id(&format!("item{}", i))).collect();
    (Compiled { preds, names, schemas }, ids)
}
