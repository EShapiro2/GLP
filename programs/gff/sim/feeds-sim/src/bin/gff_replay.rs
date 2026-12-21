//! Runs kept whole, for the replay viewer (16.12.2026): what happened, agent by agent, written for
//! `replay/index.html` to play.  Nothing here measures.  Two parts, so that the viewer can mix them:
//!
//! --part base: the graph and the followers (gen.rs, as gff_run), Feeds formed over the days with every Labeled
//!   point friend kept (feeds-sim's persons, `Persons::trace`), the acts Resilient Feeds (d = 2, 3) and Short Feeds
//!   add after it in the order feeds-sim adds them (`redundant_traced`, `shorten_traced`), and every pointer design's
//!   overlay with one post over it, fault-free (the first of gff_run's three posts, its stream) and with each crash
//!   level's phones down (gff_run's trial `--trial`).
//! --part mesh: a Mesh Feeds contract (--record) run on the Mesh Feeds core with every committed act kept
//!   (`Platform::trace`) and a scenario during it or after it, called as gff_mesh calls it, so with the same draws:
//!     none                             forming only
//!     crash-forming:S,J[:drop]         a share S of the phones off for good once a share J of the followers joined
//!     crash:S[:drop]                   a share S of the phones off after the run, nothing repairing
//!     churn:graceful|vanish:T[:drop]   unfollowing (Unfollow, then Leave and Unlink) or lost phones (off for good,
//!                                      the person back with a new phone), T times the followers, one at a time, a
//!                                      newcomer following after each
//!   and then the author posts --posts-after items (3; after the turnover too, which gff_mesh does not do).  With it,
//!   the mesh at the end of the main run delivered Plumtree-style, one post as in the base part (design index 6,
//!   gff_run's stream for the mesh).
//!
//! --part pointer: a pointer contract (--design feeds|resilient_d2|resilient_d3|backchannel_d2|backchannel_d3|short_p50)
//!   with the same scenarios, as gff_pointers runs them (scenarios.rs): Feeds formed over the days (its phones going
//!   off while forming with crash-forming), the acts the design adds after it, then the scenario and the posts, every
//!   act kept; written in the mesh part's form (events with the pointers they make and remove, steps, receipts) so
//!   the viewer plays both alike.  --careful: the careful repair.
//!
//! usage: gff_replay --part base|mesh|pointer --family F [--n N ...] --gseed G --pmille P [--seed 1] [--days 5] [--trial 0]
//!                   [--crash-levels 0.1,0.2,0.3,0.4,0.5] [--intro-p 0.5]
//!                   [--record DIR] [--scenario none] [--posts-after 3] [--snapshot-trials 20] [--marks 0,0.1,0.3,1,2]
//!                   (--js FILE --key NAME | --json FILE)
//!
//! --js writes `(window.REPLAYS = window.REPLAYS || {})[NAME] = {...};`, which index.html loads with a script tag, so
//! the page opens from the disk with no server.  Agents are numbered from 0.  Times: hundredths of an hour; a post's,
//! hundredths of a message unit.  In the mesh part, the scenario's steps come after the horizon, one unit each.

use std::collections::BTreeMap;
use std::fmt::Write;

use feeds_sim::cli::{build, Built, Opts};
use feeds_sim::contract::PREDS;
use feeds_sim::delivery::{post, Csr, Overlay, Post, UNIT};
use feeds_sim::engine::{run, Queue};
use feeds_sim::graph::Graph;
use feeds_sim::measures::{crashed, Setup};
use feeds_sim::persons::{redundant_traced, shorten_traced, CrashForming as PCrash, Persons, DAY, HOUR as FHOUR};
use feeds_sim::scenarios::{self as sc, Design, Sim};
use feeds_sim::rng::Rng;
use feeds_sim::store::{Store, NO};
use feeds_sim::world::World;
use mesh_core::api::{mesh_of, traced_run, HOUR};
use mesh_core::measures::{post_and_measure, snapshot};
use mesh_core::platform::{TR_NEW, TR_OFF, TR_STEP};
use mesh_core::rng::{PyRandom, PySum};
use mesh_core::scenarios::{churn, crash_after, ChurnConfig};
use mesh_core::simulate::CrashForming;

fn list<T: std::fmt::Display>(xs: impl IntoIterator<Item = T>) -> String {
    let mut s = String::from("[");
    for (i, x) in xs.into_iter().enumerate() {
        if i > 0 {
            s.push(',');
        }
        write!(s, "{}", x).unwrap();
    }
    s.push(']');
    s
}

fn q(s: &str) -> String {
    format!("\"{}\"", s.replace('\\', "\\\\").replace('"', "\\\""))
}

fn hund(x: f64) -> i64 {
    (x * 100.0).round() as i64
}

fn overlay_json(ov: &Overlay, n: usize) -> String {
    let pairs = |c: &Csr| {
        let mut v = Vec::new();
        for u in 0..n as u32 {
            for &w in c.of(u) {
                v.push(u);
                v.push(w);
            }
        }
        list(v)
    };
    format!("\"down\":{},\"up\":{},\"lazy\":{},\"members\":{}", pairs(&ov.down), pairs(&ov.up), pairs(&ov.lazy),
            ov.members.len())
}

fn post_json(p: &Post, n: usize) -> String {
    let arr = (0..n).map(|v| if p.holds(v as u32) { hund(p.arr[v] as f64 / UNIT as f64) } else { -1 });
    let from = (0..n).map(|v| if p.from[v] == NO { -1 } else { p.from[v] as i64 });
    format!("{{\"arr\":{},\"from\":{},\"copies\":{},\"ids\":{},\"dups\":{}}}", list(arr), list(from),
            list(p.copies.iter().copied()), list(p.ids.iter().copied()), p.dups)
}

fn label(d: &str) -> String {
    match d {
        "feeds" => "Feeds".into(),
        "mesh" => "Mesh Feeds".into(),
        "short_p50" => "Short Feeds".into(),
        _ => {
            if let Some(k) = d.strip_prefix("resilient_d") {
                format!("Resilient Feeds, {} parents", k)
            } else if let Some(k) = d.strip_prefix("backchannel_d") {
                format!("Backchannel Feeds, {} parents", k)
            } else {
                d.into()
            }
        }
    }
}

/// gff_run's designs in its order: a design's index picks its post streams.
const DESIGNS: [&str; 7] = ["feeds", "resilient_d2", "resilient_d3", "backchannel_d2", "backchannel_d3", "short_p50", "mesh"];

/// The crash levels and their phones down (gff_run's trial `trial`), and one post per level over an overlay.
struct Posts {
    levels: Vec<(String, f64)>,
    masks: Vec<Vec<bool>>,
}

impl Posts {
    fn new(o: &Opts, n: usize, author: u32, followers: &[u32], seed: u64, trial: usize) -> Posts {
        let levels_s = o.str("crash-levels").unwrap_or("0.1,0.2,0.3,0.4,0.5").to_string();
        let levels: Vec<(String, f64)> = levels_s.split(',').filter(|s| !s.is_empty())
            .map(|s| (s.to_string(), s.parse().expect("a crash level"))).collect();
        let setup = Setup { n, author, followers, levels: &levels, trials: trial + 1, seed };
        let mut masks = Vec::new();
        for (li, (_, f)) in levels.iter().enumerate() {
            let mut m = vec![false; n];
            crashed(&setup, li, *f, trial, &mut m);
            masks.push(m);
        }
        Posts { levels, masks }
    }

    fn down_json(&self, n: usize) -> String {
        let mut s = String::from("{");
        for (li, (name, _)) in self.levels.iter().enumerate() {
            if li > 0 {
                s.push(',');
            }
            write!(s, "{}:{}", q(name), list((0..n).filter(|&v| self.masks[li][v]))).unwrap();
        }
        s.push('}');
        s
    }

    fn design_json(&self, d: &str, ov: &Overlay, n: usize, seed: u64, p: &mut Post) -> String {
        let di = DESIGNS.iter().position(|&x| x == d).expect("a design") as u64;
        let mut out = format!("{{\"name\":{},\"label\":{},{},\"posts\":{{", q(d), q(&label(d)), overlay_json(ov, n));
        // fault-free: the first of measure's posts (its stream); each level: a stream of its own
        let mut rng = Rng::stream(seed, 100 + di);
        post(ov, &vec![false; n], p, &mut rng);
        write!(out, "\"0\":{}", post_json(p, n)).unwrap();
        for (li, (name, _)) in self.levels.iter().enumerate() {
            let mut rng = Rng::stream(seed, 5_000_000 + di * 100 + li as u64);
            post(ov, &self.masks[li], p, &mut rng);
            write!(out, ",{}:{}", q(name), post_json(p, n)).unwrap();
        }
        out.push_str("}}");
        out
    }
}

fn meta_json(b: &Built, seed: u64, days: f64, trial: usize) -> String {
    let fam = &b.fam;
    let layout = match fam.family.as_str() {
        "grid" | "kleinberg" => "grid",
        "ws" => "ring",
        _ => "force",
    };
    format!("\"family\":{},\"n\":{},\"gseed\":{},\"pmille\":{},\"seed\":{},\"days\":{},\"trial\":{},\"author\":{},\
             \"followers\":{},\"layout\":{},\"cols\":{}",
            q(&fam.family), b.n, b.gseed, b.pmille, seed, days, trial, b.author - 1, b.followers.len(), q(layout),
            fam.cols.unwrap_or(0))
}

fn base(o: &Opts, b: &Built) -> String {
    let n = b.n;
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let trial: usize = o.get("trial", 0);
    let author = b.author - 1;
    let followers: Vec<u32> = b.followers.iter().map(|&u| u - 1).collect();
    let mut e0: Vec<(u32, u32)> = b.edges.iter().map(|&(u, v)| (u - 1, v - 1)).collect();
    let g = Graph::from_edges(n, &mut e0);
    let mut follower = vec![false; n];
    for &f in &followers {
        follower[f as usize] = true;
    }
    // Feeds formed as run_designs forms it, every pointer kept
    let mut persons = Persons::new(seed, author, follower);
    persons.trace = Some(Vec::new());
    let mut w = World::new(Store::new(n, PREDS.len()), &g, persons);
    let mut qu = Queue::new();
    w.persons.start(&mut w.st, &g, &mut qu);
    run(&mut w, &mut qu, (days * DAY as f64) as u64);
    let feeds_st = std::mem::replace(&mut w.st, Store::new(0, PREDS.len()));
    let mut tally = w.tally;
    let ftrace = w.persons.trace.take().unwrap();
    let feeds_joined = followers.iter().filter(|&&a| feeds_st.count_at(a, 0) > 0).count();

    let mut out = String::with_capacity(1 << 24);
    write!(out, "{{\"part\":\"base\",\"meta\":{{{},\"feeds_joined\":{}}}", meta_json(b, seed, days, trial), feeds_joined)
        .unwrap();
    let mut e = Vec::with_capacity(b.edges.len() * 2);
    for &(u, v) in &b.edges {
        e.push(u - 1);
        e.push(v - 1);
    }
    write!(out, ",\"edges\":{},\"followers\":{}", list(e), list(followers.iter().copied())).unwrap();
    write!(out, ",\"feeds\":{}", list(ftrace.iter().map(|&(t, a, c)| format!("[{},{},{}]",
        hund(t as f64 / FHOUR as f64), a, c)))).unwrap();

    // the extensions' acts after Feeds formed, in feeds-sim's order (the same stores as run_designs builds)
    let p_intro: f64 = o.get("intro-p", 0.5);
    let mut stores: BTreeMap<usize, Store> = BTreeMap::new();
    let steps = |tr: Vec<(u8, u32, u32, u32)>| list(tr.iter().map(|s| format!("[{},{},{},{}]", s.0, s.1, s.2, s.3)));
    out.push_str(",\"steps\":{");
    for (i, d) in [2usize, 3].iter().enumerate() {
        let mut tr = Some(Vec::new());
        let st = redundant_traced(&feeds_st, &g, author, *d, seed, &mut tally, &mut tr);
        stores.insert(*d, st);
        if i > 0 {
            out.push(',');
        }
        write!(out, "\"resilient_d{}\":{}", d, steps(tr.unwrap())).unwrap();
    }
    let mut tr = Some(Vec::new());
    let (short_st, _) = shorten_traced(&feeds_st, &g, author, p_intro, seed, &mut tally, &mut tr);
    write!(out, ",\"short_p50\":{}}}", steps(tr.unwrap())).unwrap();

    let posts = Posts::new(o, n, author, &followers, seed, trial);
    write!(out, ",\"down\":{}", posts.down_json(n)).unwrap();
    let mut p = Post::new(n);
    out.push_str(",\"designs\":[");
    for (i, d) in DESIGNS[..6].iter().enumerate() {
        let ov = match *d {
            "feeds" => Overlay::from_pointers(&feeds_st, &g, author, false),
            "short_p50" => Overlay::from_pointers(&short_st, &g, author, false),
            _ => {
                let dd: usize = d[d.len() - 1..].parse().unwrap();
                Overlay::from_pointers(&stores[&dd], &g, author, d.starts_with("backchannel"))
            }
        };
        if i > 0 {
            out.push(',');
        }
        out.push_str(&posts.design_json(d, &ov, n, seed, &mut p));
    }
    out.push_str("]}");
    eprintln!("gff_replay base: {} n {} g{}: {} followers, Feeds joined {}, {} Feeds pointers", b.fam.family, n, b.gseed,
              followers.len(), feeds_joined, ftrace.len());
    out
}

fn mesh(o: &Opts, b: &Built) -> String {
    let n = b.n;
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let trial: usize = o.get("trial", 0);
    let items: usize = o.get("items", 3);
    let record = feeds_sim::cli::record(&o);
    let scen = o.str("scenario").unwrap_or("none").to_string();
    let parts: Vec<&str> = scen.split(':').collect();
    let drop_links = parts.last() == Some(&"drop");
    let posts_after: usize = o.get("posts-after", 3);
    let trials: usize = o.get("snapshot-trials", 20);
    let horizon = days * 86400.0;

    // the main run as gff_mesh starts it, every committed act kept
    let mut order = b.edges.clone();
    PyRandom::seed(seed.wrapping_add(7_000_000)).shuffle(&mut order);
    let crash = if parts[0] == "crash-forming" {
        let v: Vec<f64> = parts[1].split(',').map(|x| x.parse().expect("crash-forming:SHARE,JOINED")).collect();
        Some(CrashForming { share: v[0], joined: v[1], rng: PyRandom::seed(seed + 1000), drop: drop_links })
    } else {
        None
    };
    let (mut pf, mut g, run_rec) = traced_run(&record, n, &order, b.author, b.followers.clone(), days, items, seed, crash);
    drop(order);
    let (partners, members) = mesh_of(&pf, n, b.author);
    let joined_main = pf.rec.n_join();

    // the scenario after it, as gff_mesh calls it (seed + 2000 for its draws)
    let sum = PySum { compensated: false };
    let mut erng = PyRandom::seed(seed + 2000);
    let mut churn_info = String::from("null");
    match parts[0] {
        "none" => {}
        "crash-forming" => {
            let _ = snapshot(&pf, n, &mut erng, trials, &sum);
            let _ = post_and_measure(&mut pf, n, posts_after, horizon, "after_run", &sum);
        }
        "crash" => {
            let frac: f64 = parts[1].parse().expect("crash:SHARE");
            let _ = crash_after(&mut pf, n, &mut erng, frac, posts_after, horizon, trials, drop_links, &sum);
        }
        "churn" => {
            let marks_s = o.str("marks").unwrap_or("0,0.1,0.3,1,2").to_string();
            let marks: Vec<f64> = marks_s.split(',').map(|x| x.parse().expect("--marks")).collect();
            let turnover: f64 = parts.get(2).and_then(|x| x.parse().ok()).unwrap_or(1.0);
            let cfg = ChurnConfig { vanish: parts[1] == "vanish", turnover, marks, trials, drop: drop_links };
            let (_, n0, agents) = churn(&mut pf, &mut g, n, &mut erng, &cfg, horizon, &sum);
            churn_info = format!("{{\"initial_members\":{},\"agents_at_end\":{}}}", n0, agents);
            let na = pf.agents();
            let _ = post_and_measure(&mut pf, na, posts_after, horizon, "after_turnover", &sum);
        }
        x => panic!("unknown scenario {}", x),
    }

    // times: the run's in hours; marks with no time of their own take the crash's hour (while forming); from the
    // first step mark on, each step is one unit after the horizon, its acts spread evenly inside it
    let tr = pf.trace.take().unwrap();
    let hz = days * 24.0;
    let crash_h = run_rec.crashed.map(|c| c.0);
    let first_step = tr.iter().position(|e| e.act == TR_STEP).unwrap_or(tr.len());
    let mut times = vec![0f64; tr.len()];
    let mut last = 0.0;
    for i in 0..first_step {
        let e = &tr[i];
        times[i] = if e.t.is_nan() { crash_h.unwrap_or(last) } else { e.t / HOUR };
        last = times[i];
    }
    let mut steps: Vec<(f64, u32, u32)> = Vec::new();
    let mut i = first_step;
    while i < tr.len() {
        let s = steps.len() as f64;
        let (kind, k) = (tr[i].parties[0], tr[i].parties[1]);
        let mut j = i + 1;
        while j < tr.len() && tr[j].act != TR_STEP {
            j += 1;
        }
        times[i] = hz + s;
        let m = (j - i - 1) as f64;
        for (r, x) in (i + 1..j).enumerate() {
            times[x] = hz + s + 0.9 * (r as f64 + 1.0) / (m + 1.0);
        }
        steps.push((hz + s, kind, k));
        i = j;
    }

    let agents = pf.agents();
    let mut out = String::with_capacity(1 << 23);
    write!(out, "{{\"part\":\"mesh\",\"meta\":{{{},\"record\":{},\"contract\":{},\"scenario\":{},\"agents\":{},\
                 \"mesh_joined\":{},\"horizon_h\":{},\"crashed\":{},\"churn\":{}}}",
           meta_json(b, seed, days, trial), q(&record), q(record.rsplit('/').next().unwrap_or(&record)), q(&scen),
           agents, joined_main, hz,
           run_rec.crashed.map_or("null".to_string(), |c| format!("[{},{},{}]", c.0, c.1, c.2)), churn_info).unwrap();
    let init: Vec<String> = b.adj[b.author as usize].iter().map(|&f| format!("[{},{}]", f - 1, b.author - 1)).collect();
    write!(out, ",\"initial_links\":{}", list(init)).unwrap();
    write!(out, ",\"acts\":{}", list(pf.sch.iter().map(|s| q(&s.name)))).unwrap();
    let roles = |s: &mesh_core::schema::Schema| list(std::iter::once(s.init).chain(s.participants.iter().cloned())
        .map(|r| q(&s.vars[r])));
    write!(out, ",\"roles\":{}", list(pf.sch.iter().map(roles))).unwrap();
    // events: [time, act, [parties], [[holder, partner, made], ...]]; act -1 a phone off [x], -2 a new phone [new, old]
    out.push_str(",\"events\":[");
    let mut nev = 0;
    for (i, ev) in tr.iter().enumerate() {
        if ev.act == TR_STEP {
            continue;
        }
        if nev > 0 {
            out.push(',');
        }
        nev += 1;
        let act: i64 = match ev.act {
            TR_OFF => -1,
            TR_NEW => -2,
            a => a as i64,
        };
        let links = list(ev.links.iter().map(|&(a, c, m)| format!("[{},{},{}]", a - 1, c - 1, m as u8)));
        write!(out, "[{},{},{},{}]", hund(times[i]), act, list(ev.parties.iter().map(|&x| x as i64 - 1)), links).unwrap();
    }
    out.push(']');
    write!(out, ",\"steps\":{}", list(steps.iter().map(|&(t, k, j)| format!("[{},{},{}]", hund(t), k, j)))).unwrap();
    // receipts: [agent, item, from, time], the time that of the act that gave it
    let mut item_names: Vec<u32> = Vec::new();
    let mut rec_out = Vec::new();
    for (r, &(x, it, f, _)) in pf.rec.receipts.iter().enumerate() {
        let k = match item_names.iter().position(|&y| y == it) {
            Some(k) => k,
            None => {
                item_names.push(it);
                item_names.len() - 1
            }
        };
        let tt = times[pf.receipt_trace[r] as usize];
        rec_out.push(format!("[{},{},{},{}]", x - 1, k, f as i64 - 1, hund(tt)));
    }
    write!(out, ",\"items\":{}", list(item_names.iter().map(|&it| q(&pf.names.show(it))))).unwrap();
    write!(out, ",\"receipts\":{}", list(rec_out)).unwrap();
    // joins: those of the main run at their hour; a newcomer's in the scenario at its step, from the trace
    let mut join_t: BTreeMap<u32, f64> = BTreeMap::new();
    for &(x, t) in &pf.rec.join {
        if t <= horizon {
            join_t.insert(x, t / HOUR);
        }
    }
    let pointer_made = |e: &mesh_core::platform::TraceEv, x: u32| e.links.iter().any(|&(h, _, m)| m && h == x);
    for (i, e) in tr.iter().enumerate().skip(first_step) {
        for &(h, _, m) in &e.links {
            if m && !join_t.contains_key(&h) && pointer_made(e, h) {
                join_t.insert(h, times[i]);
            }
        }
    }
    write!(out, ",\"joins\":{}", list(pf.rec.join.iter().map(|&(x, _)| {
        format!("[{},{}]", x - 1, hund(*join_t.get(&x).unwrap_or(&hz)))
    }))).unwrap();
    let n_events = tr.len();
    drop(pf);

    // the mesh at the end of the main run, delivered Plumtree-style as gff_run does
    let mut pairs = Vec::new();
    for &u in &members {
        for &v in &partners[u as usize] {
            pairs.push((u - 1, v - 1));
        }
    }
    let keys: Vec<u32> = members.iter().map(|&u| u - 1).collect();
    let links = Csr::from_pairs(n, &pairs);
    let author = b.author - 1;
    let followers: Vec<u32> = b.followers.iter().map(|&u| u - 1).collect();
    let posts = Posts::new(o, n, author, &followers, seed, trial);
    let ov = Overlay::plumtree(&links, &keys, n, author, &mut Rng::stream(seed, 40));
    let mut p = Post::new(n);
    write!(out, ",\"design\":{}}}", posts.design_json("mesh", &ov, n, seed, &mut p)).unwrap();
    eprintln!("gff_replay mesh: {} n {} g{} {} {}: {} followers, mesh joined {}, {} trace entries, {} steps, {} agents at the end",
              b.fam.family, n, b.gseed, record.rsplit('/').next().unwrap_or(""), scen, followers.len(), joined_main,
              n_events, steps.len(), agents);
    out
}

/// The roles of SCEN_ACTS and "Takes part", for the log.
const PTR_ROLES: [&[&str]; 7] = [&["Alice", "Bob"], &["Alice", "Bob"], &["Alice", "Bob", "Carol"],
    &["introduced", "to", "consent"], &["Alice", "Carol"], &["Alice"], &["Alice"]];

fn pointer(o: &Opts, b: &Built) -> String {
    let n = b.n;
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let trial: usize = o.get("trial", 0);
    let p_intro: f64 = o.get("intro-p", 0.5);
    let dname = o.str("design").unwrap_or("feeds").to_string();
    let design = Design::from_name(&dname, p_intro);
    let di = DESIGNS.iter().position(|&x| x == dname).expect("a pointer design") as u64;
    let scen = o.str("scenario").unwrap_or("none").to_string();
    let parts: Vec<&str> = scen.split(':').collect();
    let drop_links = parts.last() == Some(&"drop");
    let careful = o.has("careful");
    let posts_after: usize = o.get("posts-after", 3);
    let trials: usize = o.get("snapshot-trials", 20);
    let author = b.author - 1;
    let followers: Vec<u32> = b.followers.iter().map(|&u| u - 1).collect();
    let mut e0: Vec<(u32, u32)> = b.edges.iter().map(|&(u, v)| (u - 1, v - 1)).collect();
    let g = Graph::from_edges(n, &mut e0);
    let mut follower = vec![false; n];
    for &f in &followers {
        follower[f as usize] = true;
    }
    // Feeds formed as gff_pointers forms it
    let mut persons = Persons::new(seed, author, follower.clone());
    persons.trace = Some(Vec::new());
    if parts[0] == "crash-forming" {
        let v: Vec<f64> = parts[1].split(',').map(|x| x.parse().expect("crash-forming:SHARE,JOINED")).collect();
        persons.crash = Some(PCrash { share: v[0], joined: v[1], rng: PyRandom::seed(seed + 1000), drop: drop_links, careful });
    }
    let mut w = World::new(Store::new(n, PREDS.len()), &g, persons);
    let mut qu = Queue::new();
    w.persons.start(&mut w.st, &g, &mut qu);
    run(&mut w, &mut qu, (days * DAY as f64) as u64);
    let feeds_st = std::mem::replace(&mut w.st, Store::new(0, PREDS.len()));
    let feeds_joined = followers.iter().filter(|&&a| feeds_st.count_at(a, 0) > 0).count();
    let ftrace = w.persons.trace.take().unwrap();
    let crashed = w.persons.crashed.take();
    let off0 = if w.persons.off.is_empty() { vec![false; n] } else { w.persons.off.clone() };

    // the design and the scenario on it, every act kept
    let mut s = Sim::new(design, di, &feeds_st, &g, author, &follower, off0, seed, true);
    s.careful = careful;
    let mut erng = PyRandom::seed(seed + 2000);
    let mut churn_info = String::from("null");
    match parts[0] {
        "none" => {}
        "crash-forming" => {
            let _ = s.snapshot(&mut erng, trials);
            let _ = s.post_and_measure(posts_after, true);
        }
        "crash" => {
            let frac: f64 = parts[1].parse().expect("crash:SHARE");
            let _ = sc::crash_after(&mut s, &mut erng, frac, posts_after, trials, drop_links);
        }
        "churn" => {
            let marks: Vec<f64> = o.str("marks").unwrap_or("0,0.1,0.3,1,2").split(',').map(|x| x.parse().expect("--marks")).collect();
            let turnover: f64 = parts.get(2).and_then(|x| x.parse().ok()).unwrap_or(1.0);
            let cfg = sc::ChurnConfig { vanish: parts[1] == "vanish", turnover, marks, trials, drop: drop_links };
            let (_, n0, agents) = sc::churn(&mut s, &mut erng, &cfg);
            churn_info = format!("{{\"initial_members\":{},\"agents_at_end\":{}}}", n0, agents);
            let _ = s.post_and_measure(posts_after, true);
        }
        x => panic!("unknown scenario {}", x),
    }

    // events: Feeds' formation at its hours (the crash's marks at its hour), then the steps, one unit each after the
    // horizon, their acts spread inside them
    let hz = days * 24.0;
    let mut events: Vec<(f64, i64, Vec<u32>, Vec<(u32, u32, bool)>)> = Vec::new();
    let mut join_t: BTreeMap<u32, f64> = BTreeMap::new();
    let mut init = Vec::new();
    let crash_tick = crashed.as_ref().map(|c| c.t);
    let mut crash_done = false;
    let push_crash = |events: &mut Vec<_>| {
        if let Some(c) = crashed.as_ref() {
            let h = c.t as f64 / FHOUR as f64;
            for &x in &c.gone {
                events.push((h, -1i64, vec![x], vec![]));
            }
            for &(a, x) in &c.dropped {
                events.push((h, 4i64, vec![a, x], vec![(a, x, false)]));
            }
        }
    };
    for &(t, a, c) in &ftrace {
        if t == 0 {
            init.push((a, c));
            join_t.entry(a).or_insert(0.0);
            continue;
        }
        if !crash_done && crash_tick.map_or(false, |ct| t >= ct) {
            push_crash(&mut events);
            crash_done = true;
        }
        let h = t as f64 / FHOUR as f64;
        join_t.entry(a).or_insert(h);
        events.push((h, 0, vec![a, c], vec![(a, c, true)]));
    }
    if !crash_done && crashed.is_some() {
        push_crash(&mut events);
    }
    let tr = s.trace.take().unwrap();
    let mut steps: Vec<(f64, u32, u32)> = Vec::new();
    let mut post_steps: Vec<f64> = Vec::new();
    let mut i = 0;
    while i < tr.len() {
        let st = hz + steps.len() as f64;
        let (kind, k) = if tr[i].act == -3 { (tr[i].parties[0], tr[i].parties[1]) } else { (0, 0) };
        let mut j = i + 1;
        while j < tr.len() && tr[j].act != -3 {
            j += 1;
        }
        steps.push((st, kind, k));
        if kind == 3 {
            post_steps.push(st);
        }
        let m = (j - i - 1) as f64;
        let mut left: Vec<u32> = Vec::new();
        for (r, x) in (i + 1..j).enumerate() {
            let e = &tr[x];
            let tt = st + 0.9 * (r as f64 + 1.0) / (m + 1.0);
            if e.act == sc::TAKES_PART || e.act == 0 || e.act == 1 {
                let h = e.parties[0];
                if !join_t.contains_key(&h) || left.contains(&h) {
                    join_t.insert(h, tt);
                }
            }
            if e.act == -4 {
                left.push(e.parties[0]);
            }
            events.push((tt, e.act as i64, e.parties.clone(), e.links.clone()));
        }
        i = j;
    }
    let mut out = String::with_capacity(1 << 22);
    let crashed_j = crashed.as_ref().map_or("null".to_string(), |c| {
        format!("[{},{},{}]", c.t as f64 / FHOUR as f64, c.joined, c.gone.len())
    });
    write!(out, "{{\"part\":\"pointer\",\"meta\":{{{},\"design\":{},\"contract\":{},\"scenario\":{},\"agents\":{},\
                 \"mesh_joined\":{},\"horizon_h\":{},\"crashed\":{},\"churn\":{},\"careful\":{},\"wants\":{}}}",
           meta_json(b, seed, days, trial), q(&dname), q(&label(&dname)), q(&scen), s.agents(), feeds_joined, hz,
           crashed_j, churn_info, careful, design.wants()).unwrap();
    write!(out, ",\"initial_links\":{}", list(init.iter().map(|&(a, c)| format!("[{},{}]", a, c)))).unwrap();
    write!(out, ",\"acts\":{}", list(feeds_sim::contract::SCEN_ACTS.iter().map(|x| q(x)).chain(std::iter::once(q("Takes part"))))).unwrap();
    write!(out, ",\"roles\":{}", list(PTR_ROLES.iter().map(|r| list(r.iter().map(|x| q(x)))))).unwrap();
    out.push_str(",\"events\":[");
    for (k, (t, act, ps, ls)) in events.iter().enumerate() {
        if k > 0 {
            out.push(',');
        }
        write!(out, "[{},{},{},{}]", hund(*t), act, list(ps.iter().copied()),
               list(ls.iter().map(|&(a, c, m)| format!("[{},{},{}]", a, c, m as u8)))).unwrap();
    }
    out.push(']');
    write!(out, ",\"steps\":{}", list(steps.iter().map(|&(t, k, j)| format!("[{},{},{}]", hund(t), k, j)))).unwrap();
    let names: Vec<String> = (1..=s.posts.len()).map(|k| format!("after{}", k)).collect();
    write!(out, ",\"items\":{}", list(names.iter().map(|x| q(x)))).unwrap();
    let mut rec = Vec::new();
    for (k, p) in s.posts.iter().enumerate() {
        let st = post_steps.get(k).copied().unwrap_or(hz);
        let mx = p.arr.iter().map(|x| x.1).fold(1e-9f64, f64::max);
        for &(v, a, f) in &p.arr {
            rec.push(format!("[{},{},{},{}]", v, k, if f == u32::MAX { -1 } else { f as i64 }, hund(st + 0.9 * a / mx)));
        }
    }
    write!(out, ",\"receipts\":{}", list(rec)).unwrap();
    write!(out, ",\"joins\":{}}}", list(join_t.iter().map(|(&x, &t)| format!("[{},{}]", x, hund(t))))).unwrap();
    eprintln!("gff_replay pointer: {} n {} g{} {} {}: {} followers, Feeds joined {}, {} events, {} steps, {} agents, legal {}",
              b.fam.family, n, b.gseed, dname, scen, followers.len(), feeds_joined, events.len(), steps.len(), s.agents(),
              sc::check(&s));
    out
}

fn main() {
    let o = Opts::parse(&["careful"], include_str!("gff_replay.rs"));
    feeds_sim::contract::init(o.str("contracts"));
    let b = build(&o);
    let t0 = std::time::Instant::now();
    let out = match o.str("part").unwrap_or("base") {
        "base" => base(&o, &b),
        "mesh" => mesh(&o, &b),
        "pointer" => pointer(&o, &b),
        x => panic!("--part base|mesh|pointer, not {}", x),
    };
    if let Some(path) = o.str("js") {
        let key = o.str("key").expect("--key with --js");
        let text = format!("(window.REPLAYS = window.REPLAYS || {{}})[{}] = {};\n", q(key), out);
        std::fs::write(path, text).unwrap_or_else(|e| panic!("{}: {}", path, e));
    } else if let Some(path) = o.str("json") {
        std::fs::write(path, out + "\n").unwrap_or_else(|e| panic!("{}: {}", path, e));
    } else {
        println!("{}", out);
    }
    eprintln!("gff_replay: {:.1} s", t0.elapsed().as_secs_f64());
}
