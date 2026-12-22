//! What gff_run and gff_mesh share (16.12.2026): their options, and the instance a family, a graph seed and an
//! audience give (gen.rs: Python's graphs and draws).

use std::collections::BTreeMap;

use crate::gen::{adjacency, capped_demand, demand, family, thin_demand, Family};
use crate::json::J;
use mesh_core::rng::PyRandom;

/// The Mesh Feeds record that ../record.sh prints from programs/gff (full-schemas.txt and Mesh-Feeds.glp).
pub const RECORD: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../records/Mesh-Feeds");

/// The record to read: --record, else GFF_RECORD, else RECORD; it stops with a message if the record is not there.
pub fn record(o: &Opts) -> String {
    let r = o.str("record").map(|s| s.to_string())
        .or_else(|| std::env::var("GFF_RECORD").ok().filter(|s| !s.is_empty()))
        .unwrap_or_else(|| RECORD.to_string());
    if !std::path::Path::new(&r).join("full-schemas.txt").is_file() {
        eprintln!("no Mesh Feeds record at {}: print it with programs/gff/sim/record.sh, or give one by --record DIR or GFF_RECORD", r);
        std::process::exit(2);
    }
    r
}

pub struct Opts(pub BTreeMap<String, String>);

impl Opts {
    /// --key value pairs; the keys in `flags` take no value.  `source` is the program's own source
    /// (`include_str!`): --help or -h prints its header comment, the usage, and exits.
    pub fn parse(flags: &[&str], source: &str) -> Opts {
        let args: Vec<String> = std::env::args().skip(1).collect();
        if args.iter().any(|a| a == "--help" || a == "-h") {
            for l in source.lines().take_while(|l| l.starts_with("//!")) {
                println!("{}", l.trim_start_matches("//!").strip_prefix(' ').unwrap_or(l.trim_start_matches("//!")));
            }
            std::process::exit(0);
        }
        let mut m = BTreeMap::new();
        let mut i = 0;
        while i < args.len() {
            let k = args[i].strip_prefix("--").unwrap_or_else(|| panic!("expected --option, got {}", args[i]));
            if flags.contains(&k) {
                m.insert(k.to_string(), "1".to_string());
                i += 1;
                continue;
            }
            let v = args.get(i + 1).unwrap_or_else(|| panic!("--{} needs a value", k));
            m.insert(k.to_string(), v.clone());
            i += 2;
        }
        Opts(m)
    }
    pub fn get<T: std::str::FromStr>(&self, k: &str, default: T) -> T {
        self.opt(k).unwrap_or(default)
    }
    pub fn opt<T: std::str::FromStr>(&self, k: &str) -> Option<T> {
        self.0.get(k).map(|v| v.parse().unwrap_or_else(|_| panic!("--{}: cannot read {}", k, v)))
    }
    pub fn str(&self, k: &str) -> Option<&str> {
        self.0.get(k).map(|s| s.as_str())
    }
    /// An option the run cannot go without: a missing one stops the run with a message, not a panic.
    pub fn need<T: std::str::FromStr>(&self, k: &str) -> T {
        self.opt(k).unwrap_or_else(|| {
            eprintln!("--{} is needed (--help prints the usage)", k);
            std::process::exit(2);
        })
    }
    pub fn has(&self, k: &str) -> bool {
        self.0.contains_key(k)
    }
    pub fn json(&self) -> J {
        J::O(self.0.iter().map(|(k, v)| (k.clone(), J::S(v.clone()))).collect())
    }
}

fn num<T: Into<J>>(x: Option<T>) -> J {
    x.map(|v| v.into()).unwrap_or(J::Null)
}

pub struct Built {
    pub fam: Family,
    pub gseed: u64,
    pub pmille: u64,
    pub n: usize,
    /// undirected, agents from 1, sorted
    pub edges: Vec<(u32, u32)>,
    pub adj: Vec<Vec<u32>>,
    pub author: u32,
    /// increasing, agents from 1
    pub followers: Vec<u32>,
    pub audience: J,
}

/// The family from the options, the graph from `random.Random(gseed)`, then the followers from the same generator:
/// pysim.demand at --pmille, or --cap N (local) or --thin N (thin, --pmille unused).
pub fn build(o: &Opts) -> Built {
    let fam = Family {
        family: o.need("family"),
        n: o.opt("n"), k: o.opt("k"), m: o.opt("m"), d: o.opt("d"), rows: o.opt("rows"), cols: o.opt("cols"),
        q: o.opt("q"), beta: o.opt("beta"), exponent: o.get("exponent", 2.0),
    };
    let gseed: u64 = o.need("gseed");
    let mut grng = PyRandom::seed(gseed);
    let (n, edges) = family(&fam, &mut grng);
    let adj = adjacency(n, &edges);
    let pmille: u64 = o.get("pmille", 0);
    let (author, fol, audience) = if let Some(t) = o.opt::<usize>("thin") {
        let (a, f, th) = thin_demand(n, &adj, &mut grng, t);
        (a, f, J::obj(vec![("shape", J::S("thin".into())), ("target", t.into()), ("p", J::F(th.p)),
                           ("followers", th.followers.into()), ("followers_just_below", th.followers_just_below.into()),
                           ("keys_tried", th.keys_tried.into()),
                           ("overshoots", J::A(th.overshoots.iter().map(|&x| x.into()).collect()))]))
    } else if let Some(c) = o.opt::<usize>("cap") {
        assert!(pmille > 0, "--pmille is needed with --cap");
        let (a, f) = capped_demand(n, &adj, pmille, &mut grng, c);
        (a, f, J::obj(vec![("shape", J::S("local".into())), ("cap", c.into())]))
    } else {
        assert!(pmille > 0, "--pmille is needed");
        let (a, f) = demand(n, &adj, pmille, &mut grng);
        (a, f, J::obj(vec![("shape", J::S("cascade".into()))]))
    };
    let followers: Vec<u32> = (1..=n as u32).filter(|&u| fol[u as usize]).collect();
    Built { fam, gseed, pmille, n, edges, adj, author, followers, audience }
}

impl Built {
    pub fn args(&self, o: &Opts, extra: Vec<(&str, J)>) -> J {
        let f = &self.fam;
        let mut kv = vec![
            ("family", J::S(f.family.clone())), ("n", num(f.n)), ("k", num(f.k)), ("m", num(f.m)), ("d", num(f.d)),
            ("rows", num(f.rows)), ("cols", num(f.cols)), ("q", num(f.q)), ("beta", num(f.beta)),
            ("exponent", J::F(f.exponent)), ("gseed", (self.gseed as usize).into()), ("pmille", (self.pmille as usize).into()),
            ("cap", num(o.opt::<usize>("cap"))), ("thin", num(o.opt::<usize>("thin"))),
        ];
        kv.extend(extra);
        J::obj(kv)
    }
}

/// Peak memory is not in std; the resident size now, in MB, from ps.
pub fn rss_mb() -> f64 {
    let out = std::process::Command::new("ps").args(["-o", "rss=", "-p", &std::process::id().to_string()]).output();
    out.ok().and_then(|o| String::from_utf8(o.stdout).ok()).and_then(|s| s.trim().parse::<f64>().ok())
        .map(|kb| kb / 1024.0).unwrap_or(0.0)
}
