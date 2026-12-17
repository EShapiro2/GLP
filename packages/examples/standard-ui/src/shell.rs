//! The Grassroots App's own screens, as the standard UI package draws them
//! (programs/gce/ui/design/README.md): a phone with a bar at its foot, Home and
//! the tabs the person keeps (People, Contracts, Activities); Home a summary of
//! her world and what waits for her; a person's page and a contract's page
//! listing their activities; and an activity's page, the contract's own UI,
//! drawn by the host in a slot.  What waits for her comes first in every list.
//!
//! The value is the world the host reads from the super-app's program:
//!   {"kind": "shell", "me": "Alice",
//!    "people": [{"id", "name", "waiting"}],
//!    "contracts": [{"id", "name", "icon", "waiting", "line"}],
//!    "home": {"waiting"},
//!    "about": [lines],   the About page's lines, its first line its title
//!    "key": "<hex>", "themes": [{"name", "title"}], "theme": "<name>",
//!    "packages": [{"name", "version", "kind", "what", "hash", "size"}]}
//! and in "home", what the super-app's program asks of the person:
//!    "asks": [{"cid", "who", "name", "text", "answers"}], "nearby": [{"cid", "id", "name"}],
//!    "introduce": [{"cid", "a", "name", "text"}], "link".
//! An activity is, as GSA stands, one installed contract (the gap of the
//! design's README).  The selection is where the person is: the pages from
//! her tab's start, joined by `/` (`people/person:bob/act:chess`).  The
//! settings are the UI style's lines: `TABS ARE People, Contracts.` keeps
//! those tabs (all three by default).
//!
//! Slots: the activity of contract `i` is slot `i`; the super-app's own
//! questions (adding someone, the store) are the slot after the contracts.
//! Picks: `offer:<contract>:<person>`, the contract's program given to the
//! person (GPD:3); `invite:<contract>:<person>`, an invitation to the contract the
//! host asks the super-app's program to send; `answer:<construct>:<value>`,
//! the person's answer to one of the program's questions; `request:<act>`, a
//! request to it; `copy:<text>`, `input:me`,
//! `input:person:<key>` and `theme:<package>`, the host's own.
use alloc::format;
use alloc::string::{String, ToString};
use alloc::vec::Vec;
use serde_json::{json, Value};

/// The look: the colours are the person's UI style, one line of it (`COLOR IS NIGHT.`, `COLOR IS PAPER.`,
/// `COLOR IS ROSE.`, or none, light), read at each call; the layout is the package itself (this one, or, built with the feature `grid`,
/// grid-ui, a home of app tiles).
pub struct Palette {
    pub bg: &'static str,
    pub surf: &'static str,
    pub surf2: &'static str,
    pub ink: &'static str,
    pub mute: &'static str,
    pub line: &'static str,
    pub acc: &'static str,
    pub red: &'static str,
    pub on_acc: &'static str,
}

const LIGHT: Palette = Palette {
    bg: "#eef0f3", surf: "#ffffff", surf2: "#f3f4f6", ink: "#111418", mute: "#6b7280",
    line: "#e5e7eb", acc: "#0f8a4a", red: "#ef4444", on_acc: "#ffffff",
};
const NIGHT: Palette = Palette {
    bg: "#0f1115", surf: "#171a21", surf2: "#232733", ink: "#e8eaed", mute: "#9aa0aa",
    line: "#2a2f3a", acc: "#3ddc84", red: "#ff5c5c", on_acc: "#0f1115",
};
const PAPER: Palette = Palette {
    bg: "#f4efe6", surf: "#fbf8f2", surf2: "#ece5d8", ink: "#2b2620", mute: "#7a6f60",
    line: "#e0d7c6", acc: "#b5542d", red: "#c0392b", on_acc: "#ffffff",
};

/// Light red, to see at a glance which screens the person's colours reach.
const ROSE: Palette = Palette {
    bg: "#fde8e8", surf: "#fff5f5", surf2: "#fbd5d5", ink: "#3b1010", mute: "#8a5a5a",
    line: "#f3c4c4", acc: "#c81e1e", red: "#7f1d1d", on_acc: "#ffffff",
};

/// The palette of this call (the package runs one call at a time, in a fresh instance).
pub(crate) static mut PAL: &Palette = &LIGHT;

pub(crate) fn pal() -> &'static Palette {
    unsafe { *core::ptr::addr_of!(PAL) }
}

/// The colours the UI style names.
pub fn colours(settings: &str) -> &'static Palette {
    for line in settings.lines() {
        match line.trim().trim_end_matches('.') {
            "COLOR IS NIGHT" => return &NIGHT,
            "COLOR IS PAPER" => return &PAPER,
            "COLOR IS ROSE" => return &ROSE,
            _ => {}
        }
    }
    &LIGHT
}

/// The layout: the tabs at the foot (the standard), or, with the feature `grid`, a home of app tiles and people,
/// as a phone's own home screen; the bar at the foot in both.
const GRID: bool = cfg!(feature = "grid");

pub(crate) const HEAD: i64 = 64;
const BAR: i64 = 64;
pub(crate) const ROW: i64 = 72;

/// A place on the screen and what a tap there does: `sel:` a new selection,
/// `pick:` a value for the host.
pub struct Hit {
    pub x: i64,
    pub y: i64,
    pub w: i64,
    pub h: i64,
    pub does: String,
}

pub struct Shell {
    pub ops: Vec<Value>,
    pub hits: Vec<Hit>,
}

impl Shell {
    pub fn tap(&self, x: i64, y: i64) -> Option<&str> {
        self.hits.iter().rev().find(|h| x >= h.x && x < h.x + h.w && y >= h.y && y < h.y + h.h).map(|h| h.does.as_str())
    }
}

fn tabs_kept(settings: &str) -> Vec<String> {
    for line in settings.lines() {
        let l = line.trim().trim_end_matches('.');
        if let Some(rest) = l.strip_prefix("TABS ARE ") {
            return rest.split(',').map(|t| t.trim().to_lowercase()).filter(|t| !t.is_empty()).collect();
        }
    }
    ["people", "contracts", "activities"].iter().map(|t| t.to_string()).collect()
}

pub(crate) fn n(v: &Value) -> i64 {
    v.as_i64().unwrap_or(0)
}

pub(crate) fn s<'a>(v: &'a Value) -> &'a str {
    v.as_str().unwrap_or("")
}

/// The colour of a name, the same for the same name everywhere.
pub(crate) fn colour(id: &str) -> &'static str {
    const C: [&str; 8] = ["#e76f51", "#2a9d8f", "#6d597a", "#457b9d", "#d08c2f", "#5a8f29", "#b5476b", "#3d5a80"];
    let mut h: u32 = 7;
    for b in id.bytes() {
        h = h.wrapping_mul(31).wrapping_add(b as u32);
    }
    C[(h % 8) as usize]
}

fn initial(name: &str) -> String {
    name.chars().next().map(|c| c.to_uppercase().collect()).unwrap_or_default()
}

fn plural(k: i64, one: &str, many: &str) -> String {
    format!("{} {}", k, if k == 1 { one } else { many })
}

pub(crate) struct Draw {
    pub ops: Vec<Value>,
    pub hits: Vec<Hit>,
    pub w: i64,
}

impl Draw {
    pub(crate) fn rect(&mut self, x: i64, y: i64, w: i64, h: i64, fill: &str) {
        self.ops.push(json!({"op": "rect", "x": x, "y": y, "w": w, "h": h, "fill": fill}));
    }
    pub(crate) fn round(&mut self, x: i64, y: i64, w: i64, h: i64, r: i64, fill: &str) {
        self.ops.push(json!({"op": "rect", "x": x, "y": y, "w": w, "h": h, "r": r, "fill": fill}));
    }
    pub(crate) fn line(&mut self, x1: i64, y1: i64, x2: i64, y2: i64) {
        self.ops.push(json!({"op": "line", "x1": x1, "y1": y1, "x2": x2, "y2": y2, "stroke": pal().line, "width": 1}));
    }
    pub(crate) fn circle(&mut self, x: i64, y: i64, r: i64, fill: &str) {
        self.ops.push(json!({"op": "circle", "x": x, "y": y, "r": r, "fill": fill}));
    }
    pub(crate) fn text(&mut self, x: i64, y: i64, size: i64, fill: &str, t: &str) {
        self.ops.push(json!({"op": "text", "x": x, "y": y, "size": size, "fill": fill, "text": t}));
    }
    pub(crate) fn left(&mut self, x: i64, y: i64, size: i64, fill: &str, t: &str) {
        self.ops.push(json!({"op": "text", "x": x, "y": y, "size": size, "fill": fill, "text": t, "align": "left"}));
    }
    pub(crate) fn bold(&mut self, x: i64, y: i64, size: i64, fill: &str, t: &str) {
        self.ops.push(json!({"op": "text", "x": x, "y": y, "size": size, "fill": fill, "text": t, "align": "left", "bold": 1}));
    }
    pub(crate) fn hit(&mut self, x: i64, y: i64, w: i64, h: i64, does: String) {
        self.hits.push(Hit { x, y, w, h, does });
    }
    /// Text over lines no wider than [width], its words kept whole; returns
    /// the y below it.
    pub(crate) fn para(&mut self, x: i64, mut y: i64, width: i64, size: i64, fill: &str, t: &str) -> i64 {
        let per = ((width * 20) / (size * 11)).max(8) as usize;
        let mut line = String::new();
        for word in t.split(' ') {
            if !line.is_empty() && line.chars().count() + 1 + word.chars().count() > per {
                self.left(x, y, size, fill, &line);
                y += size * 3 / 2;
                line.clear();
            }
            if !line.is_empty() {
                line.push(' ');
            }
            line.push_str(word);
        }
        if !line.is_empty() {
            self.left(x, y, size, fill, &line);
            y += size * 3 / 2;
        }
        y
    }
    pub(crate) fn avatar(&mut self, cx: i64, cy: i64, r: i64, name: &str, id: &str) {
        self.circle(cx, cy, r, colour(id));
        self.text(cx, cy, r, "#ffffff", &initial(name));
    }
    pub(crate) fn badge(&mut self, cx: i64, cy: i64, k: i64) {
        if k > 0 {
            self.circle(cx, cy, 11, pal().acc);
            self.text(cx, cy, 12, pal().on_acc, &k.to_string());
        }
    }
    /// A row of a list: its mark, its title, its line, the count waiting.
    pub(crate) fn row(&mut self, y: i64, mark: Mark, title: &str, sub: &str, waiting: i64, does: String) -> i64 {
        let w = self.w;
        self.rect(0, y, w, ROW, pal().surf);
        match mark {
            Mark::Person(name, id) => self.avatar(40, y + ROW / 2, 22, name, id),
            Mark::Icon(icon, id) => {
                self.round(18, y + ROW / 2 - 22, 44, 44, 12, colour(id));
                self.text(40, y + ROW / 2, 22, "#ffffff", icon);
            }
            Mark::Plus => {
                self.circle(40, y + ROW / 2, 22, pal().surf2);
                self.text(40, y + ROW / 2, 26, pal().acc, "+");
            }
        }
        if sub.is_empty() {
            self.bold(76, y + ROW / 2, 16, pal().ink, title);
        } else {
            self.bold(76, y + ROW / 2 - 11, 16, pal().ink, title);
            self.left(76, y + ROW / 2 + 12, 13, if waiting > 0 { pal().acc } else { pal().mute }, sub);
        }
        self.badge(w - 30, y + ROW / 2, waiting);
        self.line(76, y + ROW, w, y + ROW);
        self.hit(0, y, w, ROW, does);
        y + ROW
    }
    /// A button at the right end of the row just drawn at [y].
    pub(crate) fn action(&mut self, y: i64, label: &str, does: String, filled: bool) {
        let pw = 24 + label.chars().count() as i64 * 9;
        let x = self.w - pw - 16;
        // The row's title and line end before the button: cut, with an ellipsis, where they would run under it.
        let avail = x - 8 - 76;
        for op in self.ops.iter_mut() {
            let oy = op["y"].as_i64().unwrap_or(-1);
            if op["op"] == "text" && op["x"] == 76 && oy > y && oy < y + ROW {
                let size = op["size"].as_i64().unwrap_or(14);
                let most = ((avail * 100) / (size * 58)).max(4) as usize;
                let t = op["text"].as_str().unwrap_or("").to_string();
                if t.chars().count() > most {
                    let cut: String = t.chars().take(most - 1).collect();
                    op["text"] = Value::from(format!("{}…", cut.trim_end()));
                }
            }
        }
        self.round(x, y + ROW / 2 - 17, pw, 34, 17, if filled { pal().acc } else { pal().surf2 });
        self.text(x + pw / 2, y + ROW / 2, 14, if filled { pal().on_acc } else { pal().ink }, label);
        self.hit(x, y + ROW / 2 - 22, pw, 44, does);
    }
    pub(crate) fn section(&mut self, y: i64, t: &str) -> i64 {
        self.bold(16, y + 22, 13, pal().mute, &t.to_uppercase());
        y + 36
    }
}

pub(crate) enum Mark<'a> {
    Person(&'a str, &'a str),
    Icon(&'a str, &'a str),
    Plus,
}

fn tab_title(t: &str) -> &'static str {
    match t {
        "people" => "People",
        "contracts" => "Contracts",
        "activities" => "Activities",
        "settings" => "Settings",
        _ => "Home",
    }
}

fn tab_glyph(t: &str) -> &'static str {
    match t {
        "people" => "👥",
        "contracts" => "📄",
        "activities" => "💬",
        "settings" => "⚙",
        _ => "🏠",
    }
}

pub fn layout(world: &Value, sel: &str, settings: &str, w: i64, h: i64) -> Shell {
    unsafe {
        *core::ptr::addr_of_mut!(PAL) = colours(settings);
    }
    let mut d = Draw { ops: Vec::new(), hits: Vec::new(), w };
    let kept = tabs_kept(settings);
    let mut stack: Vec<&str> = sel.split('/').filter(|p| !p.is_empty()).collect();
    if stack.is_empty() || !(stack[0] == "home" || stack[0] == "settings" || kept.iter().any(|t| t == stack[0])) {
        stack = alloc::vec!["home"];
    }
    let tab = stack[0];
    let page = *stack.last().unwrap();
    let up = stack[..stack.len() - 1].join("/");
    let here = stack.join("/");
    let go = |p: &str| format!("sel:{}/{}", here, p);

    let people = world["people"].as_array().cloned().unwrap_or_default();
    let contracts = world["contracts"].as_array().cloned().unwrap_or_default();
    let me = s(&world["me"]);
    let home_waiting = n(&world["home"]["waiting"]);
    let waiting_all: i64 = contracts.iter().map(|c| n(&c["waiting"])).sum::<i64>() + home_waiting;
    // What waits first, then the rest, each in the order given.
    let mut order: Vec<usize> = (0..contracts.len()).collect();
    order.sort_by_key(|&i| if n(&contracts[i]["waiting"]) > 0 { 0 } else { 1 });

    d.rect(0, 0, w, h, pal().bg);
    let body = HEAD;
    let foot = h - BAR;

    // The page.
    let contract_of = |id: &str| contracts.iter().position(|c| s(&c["id"]) == id);
    // A page of the shell's own scrolls: it is drawn below the screen, from h on, and seen through the window
    // between the head and the bar (the display list's scroll region).  A page that is a slot does not.
    let scrolls = !page.starts_with("act:");
    let si = d.ops.len();
    if scrolls {
        d.ops.push(Value::Null);
        d.ops.push(Value::Null);
    }
    let body = if scrolls { h } else { body };
    let mut y = body;
    let mut title = String::from(tab_title(tab));
    let mut subtitle = String::new();
    let mut mark: Option<(String, String, bool)> = None; // (glyph or name, id, is person)
    let slot = |d: &mut Draw, i: usize, y: i64| {
        d.ops.push(json!({"op": "slot", "index": i, "x": 0, "y": y, "w": w, "h": foot - y}));
    };
    if page == "home" && GRID {
        title = String::from("Grassroots");
        mark = Some((String::from(me), String::from(s(&world["key"])), true));
        y += 12;
        d.bold(16, y + 16, 22, pal().ink, &format!("Hello, {}", me));
        y += 40;
        if waiting_all > 0 {
            let words = if waiting_all == 1 { String::from("1 thing waits for you") } else { format!("{} things wait for you", waiting_all) };
            d.round(16, y, w - 32, 44, 22, pal().acc);
            d.text(w / 2, y + 22, 15, pal().on_acc, &words);
            let to = if home_waiting > 0 { go("add") } else {
                let i = order[0];
                go(&format!("act:{}", s(&contracts[i]["id"])))
            };
            d.hit(16, y, w - 32, 44, to);
            y += 56;
        }
        let cols = 4;
        let tw = (w - 32) / cols;
        y = d.section(y, "Apps");
        let mut k = 0;
        for i in 0..=contracts.len() {
            let x = 16 + (k % cols) * tw;
            let ty = y + (k / cols) * 96;
            let cx = x + tw / 2;
            if i < contracts.len() {
                let c = &contracts[i];
                d.round(cx - 30, ty, 60, 60, 16, colour(s(&c["id"])));
                d.text(cx, ty + 30, 28, "#ffffff", s(&c["icon"]));
                d.text(cx, ty + 76, 12, pal().ink, s(&c["name"]));
                d.badge(cx + 28, ty + 2, n(&c["waiting"]));
                d.hit(x, ty, tw, 92, go(&format!("act:{}", s(&c["id"]))));
            } else {
                d.round(cx - 30, ty, 60, 60, 16, pal().surf2);
                d.text(cx, ty + 30, 30, pal().acc, "+");
                d.text(cx, ty + 76, 12, pal().mute, "Get more");
                d.hit(x, ty, tw, 92, go("store"));
            }
            k += 1;
        }
        y += ((k + cols - 1) / cols) * 96 + 8;
        y = d.section(y, "People");
        let mut k = 0;
        for i in 0..=people.len() {
            let x = 16 + (k % cols) * tw;
            let ty = y + (k / cols) * 96;
            let cx = x + tw / 2;
            if i < people.len() {
                let p = &people[i];
                d.avatar(cx, ty + 30, 30, s(&p["name"]), s(&p["id"]));
                d.text(cx, ty + 76, 12, pal().ink, s(&p["name"]));
                d.hit(x, ty, tw, 92, go(&format!("person:{}", s(&p["id"]))));
            } else {
                d.circle(cx, ty + 30, 30, pal().surf2);
                d.text(cx, ty + 30, 30, pal().acc, "+");
                d.text(cx, ty + 76, 12, pal().mute, "Add");
                d.badge(cx + 26, ty + 6, home_waiting);
                d.hit(x, ty, tw, 92, go("add"));
            }
            k += 1;
        }
    } else if page == "home" {
        title = String::from(me);
        mark = Some((String::from(me), String::from(me), true));
        d.rect(0, y, w, 8, pal().bg);
        y += 12;
        d.bold(16, y + 16, 22, pal().ink, "Welcome to Grassroots");
        let summary = if people.is_empty() && contracts.is_empty() {
            String::from("Your app is ready. It works with the people you know, directly, with no server in the middle.")
        } else {
            format!(
                "You have {}, {} and {}. {}",
                plural(people.len() as i64, "person", "people"),
                plural(contracts.len() as i64, "contract", "contracts"),
                plural(contracts.len() as i64, "activity", "activities"),
                if waiting_all == 0 { String::from("Nothing waits for you.") } else if waiting_all == 1 { String::from("1 thing waits for you.") } else { format!("{} things wait for you.", waiting_all) }
            )
        };
        y = d.para(16, y + 44, w - 32, 15, pal().mute, &summary) + 4;
        if people.is_empty() {
            let bw = w - 32;
            d.round(16, y, bw, 48, 24, pal().acc);
            d.text(16 + bw / 2, y + 24, 16, pal().on_acc, "Add someone");
            d.hit(16, y, bw, 48, go("add"));
            y += 60;
        }
        // What the super-app's program asks her, and whom she may befriend, answered here; then the apps that wait.
        y = asking(&mut d, y, w, &world["home"]);
        if waiting_all > home_waiting {
            y = d.section(y + 8, "Waiting for you");
            for &i in order.iter().filter(|&&i| n(&contracts[i]["waiting"]) > 0) {
                let c = &contracts[i];
                y = d.row(y, Mark::Icon(s(&c["icon"]), s(&c["id"])), s(&c["name"]), s(&c["line"]), n(&c["waiting"]), go(&format!("act:{}", s(&c["id"]))));
            }
        }
        y = d.section(y + 8, "Your world");
        let stats = [("people", people.len() as i64, "people"), ("contracts", contracts.len() as i64, "contracts"), ("activities", contracts.len() as i64, "activities")];
        let sw = (w - 32 - 16) / 3;
        for (k, (t, count, label)) in stats.iter().enumerate() {
            let x = 16 + k as i64 * (sw + 8);
            d.round(x, y, sw, 64, 16, pal().surf2);
            d.bold(x + 12, y + 24, 22, pal().ink, &count.to_string());
            d.left(x + 12, y + 48, 13, pal().mute, label);
            if kept.iter().any(|kt| kt == t) {
                d.hit(x, y, sw, 64, format!("sel:{}", t));
            }
        }
        y += 76;
        let _ = y;
    } else if page == "people" {
        let mut ps: Vec<&Value> = people.iter().collect();
        ps.sort_by_key(|p| if n(&p["waiting"]) > 0 { 0 } else { 1 });
        for p in ps {
            let name = s(&p["name"]);
            y = d.row(y, Mark::Person(name, s(&p["id"])), name, "", n(&p["waiting"]), go(&format!("person:{}", s(&p["id"]))));
        }
        d.row(y, Mark::Plus, "Add someone", "By a link, or nearby", home_waiting, go("add"));
    } else if page == "contracts" || page == "activities" {
        for &i in &order {
            let c = &contracts[i];
            let sub = if page == "contracts" { String::from("1 activity") } else { String::from(s(&c["line"])) };
            let to = if page == "contracts" { format!("contract:{}", s(&c["id"])) } else { format!("act:{}", s(&c["id"])) };
            y = d.row(y, Mark::Icon(s(&c["icon"]), s(&c["id"])), s(&c["name"]), &sub, n(&c["waiting"]), go(&to));
        }
        if page == "contracts" {
            d.row(y, Mark::Plus, "Get more contracts", "From friends or the store", 0, go("store"));
        }
    } else if let Some(id) = page.strip_prefix("person:") {
        // As GSA stands, which activities are with whom is not known (the design's gap): the page offers to
        // start something with the person, an invitation to each contract, which the super-app's program sends.
        let p = people.iter().find(|p| s(&p["id"]) == id);
        let name = p.map(|p| s(&p["name"])).unwrap_or(id);
        title = String::from(name);
        mark = Some((String::from(name), String::from(id), true));
        y = d.row(y + 8, Mark::Plus, "Give them a name", "Only you see it", 0, format!("pick:input:person:{}", id));
        y = d.section(y + 4, "Start something");
        if order.is_empty() {
            y = d.para(16, y + 8, w - 32, 15, pal().mute, "No apps yet. Install one from Home, where your friends offer theirs.") + 8;
        }
        for &i in &order {
            let c = &contracts[i];
            y = d.row(y, Mark::Icon(s(&c["icon"]), s(&c["id"])), s(&c["name"]), &format!("Invite {}", name), 0,
                      format!("pick:invite:{}:{}", s(&c["id"]), id));
        }
        // GPD:3, Offer: the person gives the friend an app she has, its program forwarded to them.
        if !order.is_empty() {
            y = d.section(y + 4, "Give them an app");
        }
        for &i in &order {
            let c = &contracts[i];
            y = d.row(y, Mark::Icon(s(&c["icon"]), s(&c["id"])), s(&c["name"]), &format!("Give it to {}", name), 0,
                      format!("pick:offer:{}:{}", s(&c["id"]), id));
        }
        let _ = y;
    } else if let Some(id) = page.strip_prefix("contract:") {
        if let Some(i) = contract_of(id) {
            let c = &contracts[i];
            title = String::from(s(&c["name"]));
            subtitle = String::from("contract");
            mark = Some((String::from(s(&c["icon"])), String::from(id), false));
            y = d.section(y + 4, "Activities");
            d.row(y, Mark::Icon(s(&c["icon"]), id), s(&c["name"]), s(&c["line"]), n(&c["waiting"]), go(&format!("act:{}", id)));
        }
    } else if let Some(id) = page.strip_prefix("act:") {
        if let Some(i) = contract_of(id) {
            let c = &contracts[i];
            title = String::from(s(&c["name"]));
            subtitle = String::from(s(&c["line"]));
            mark = Some((String::from(s(&c["icon"])), String::from(id), false));
            // The contract's own UI from the top: it draws its own header, whose back the host takes up.
            slot(&mut d, i, 0);
        }
    } else if page == "settings" {
        // Settings: who you are here, the layout and the colours, the devices you accepted, the packages, how the
        // app is built, and what in it is grassroots.
        let key = s(&world["key"]);
        title = String::from("Settings");
        y += 12;
        d.round(16, y, w - 32, 132, 16, pal().surf);
        d.avatar(56, y + 40, 26, me, if key.is_empty() { me } else { key });
        d.bold(94, y + 30, 20, pal().ink, me);
        d.left(94, y + 54, 12, pal().mute, "Tap to change the name you see here");
        d.hit(16, y, w - 32, 72, String::from("pick:input:me"));
        if !key.is_empty() {
            d.left(32, y + 86, 11, pal().mute, "YOUR KEY, WHICH IS YOU ON THE NETWORK");
            let short = if key.len() > 24 { format!("{} … {}", &key[..12], &key[key.len() - 12..]) } else { String::from(key) };
            d.left(32, y + 110, 14, pal().ink, &short);
            let pw = 64;
            d.round(w - 32 - pw - 8, y + 94, pw, 30, 15, pal().surf2);
            d.text(w - 32 - pw / 2 - 8, y + 109, 13, pal().ink, "Copy");
            d.hit(w - 32 - pw - 8, y + 88, pw, 42, format!("pick:copy:{}", key));
        }
        y += 144;
        // A choice among options, one row each, the one chosen marked.
        let choice = |d: &mut Draw, mut y: i64, opts: &[Value], on: &str, pick: &str| -> i64 {
            for t in opts {
                let chosen = s(&t["name"]) == on;
                d.rect(0, y, w, 52, pal().surf);
                d.circle(32, y + 26, 10, if chosen { pal().acc } else { pal().surf2 });
                if chosen {
                    d.circle(32, y + 26, 4, pal().on_acc);
                }
                d.bold(56, y + 26, 15, pal().ink, s(&t["title"]));
                d.left(w - 16 - 7 * s(&t["line"]).chars().count() as i64, y + 26, 12, pal().mute, s(&t["line"]));
                d.line(56, y + 52, w, y + 52);
                d.hit(0, y, w, 52, format!("pick:{}:{}", pick, s(&t["name"])));
                y += 52;
            }
            y
        };
        let layouts = world["layouts"].as_array().cloned().unwrap_or_default();
        if layouts.len() > 1 {
            y = d.section(y, "Layout");
            y = choice(&mut d, y, &layouts, s(&world["layout"]), "layout") + 8;
        }
        let cols = world["colors"].as_array().cloned().unwrap_or_default();
        if cols.len() > 1 {
            y = d.section(y, "Colors");
            y = choice(&mut d, y, &cols, s(&world["color"]), "color") + 8;
        }
        y = d.section(y, "Devices you accepted");
        let vouched = world["vouched"].as_array().cloned().unwrap_or_default();
        for v in &vouched {
            y = d.row(y, Mark::Person(s(&v["name"]), s(&v["id"])), s(&v["name"]), "Accepted without proof", 0, String::new());
        }
        let top = y;
        y = d.row(y, Mark::Plus, "Accept a device", "A bot: paste its link to befriend it", 0, String::from("pick:ask:vouch:Its link or key/k"));
        d.action(top, "Accept", String::from("pick:ask:vouch:Key/k"), false);
        y += 8;
        let pk = world["packages"].as_array().map(|a| a.len()).unwrap_or(0) as i64;
        y = d.row(y, Mark::Plus, "Packages on this phone", &plural(pk, "package", "packages"), 0, go("packages"));
        let _ = y;
    } else if page == "packages" {
        title = String::from("Packages");
        y = d.para(16, y + 20, w - 32, 13, pal().mute, "Code this phone runs beside GLP, each named by its hash: logic packages that contracts call, and UI packages that draw.") + 4;
        let pkgs = world["packages"].as_array().cloned().unwrap_or_default();
        for p in &pkgs {
            let name = format!("{} {}", s(&p["name"]), s(&p["version"]));
            let hash = s(&p["hash"]);
            let short = if hash.len() > 10 { &hash[..10] } else { hash };
            let sub = format!("{} · {} · {}", s(&p["what"]), short, s(&p["size"]));
            let icon = if s(&p["kind"]) == "ui" { "▦" } else { "ƒ" };
            y = d.row(y, Mark::Icon(icon, s(&p["name"])), &name, &sub, 0, format!("pick:copy:{}", hash));
        }
    } else if page == "add" {
        title = String::from("Add someone");
        let hm = &world["home"];
        y = asking(&mut d, y, w, hm);
        y = d.section(y + 8, "Nearby");
        let top = y;
        y = d.row(y, Mark::Plus, "Open your place", "People near you can find you", 0, String::from("pick:request:open_place"));
        d.action(top, "Open", String::from("pick:request:open_place"), true);
        let top = y;
        y = d.row(y, Mark::Plus, "Close your place", "No one can find you nearby", 0, String::from("pick:request:close_place"));
        d.action(top, "Close", String::from("pick:request:close_place"), false);
        if hm["nearby"].as_array().map_or(true, |v| v.is_empty()) {
            y = d.para(16, y + 18, w - 32, 13, pal().mute, "When you and someone near you both open your place, you meet, and can become friends.") + 4;
        }
        y = d.section(y + 8, "By link");
        let link = s(&hm["link"]);
        if link.is_empty() {
            let top = y;
            y = d.row(y, Mark::Plus, "Make an invitation link", "Send it to someone far away", 0, String::from("pick:request:invite_link"));
            d.action(top, "Make", String::from("pick:request:invite_link"), true);
        } else {
            d.rect(0, y, w, 8, pal().surf);
            let yy = d.para(16, y + 22, w - 120, 12, pal().ink, link);
            d.rect(0, y + 8, w, yy - y + 4, pal().surf);
            d.para(16, y + 22, w - 120, 12, pal().ink, link);
            d.round(w - 96, y + 14, 80, 34, 17, pal().acc);
            d.text(w - 56, y + 31, 14, pal().on_acc, "Copy");
            d.hit(w - 96, y + 10, 80, 42, format!("pick:copy:{}", link));
            y = yy + 12;
            d.line(16, y, w, y);
        }
        let top = y;
        y = d.row(y, Mark::Plus, "Open a link you got", "Paste the link someone sent you", 0, String::from("pick:ask:open_link:Link"));
        d.action(top, "Open", String::from("pick:ask:open_link:Link"), false);
        let intros = hm["introduce"].as_array().cloned().unwrap_or_default();
        if !intros.is_empty() {
            y = d.section(y + 8, "Introduce your friends");
            for i in &intros {
                let top = y;
                y = d.row(y, Mark::Person(s(&i["name"]), s(&i["a"])), s(&i["text"]), "", 0, String::new());
                d.action(top, "Introduce", format!("pick:answer:{}:introduce", s(&i["cid"])), false);
            }
        }
        y += 8;
        d.row(y, Mark::Plus, "More", "Trust a compiler, install, the directory", 0, go("more"));
    } else if page == "store" {
        title = String::from("Get more contracts");
        y = d.para(16, y + 20, w - 32, 13, pal().mute, "Apps this phone carries, each a contract compiled and certified. Getting one trusts the compiler that certified it.") + 4;
        let cat = world["catalog"].as_array().cloned().unwrap_or_default();
        for c in &cat {
            let top = y;
            let id = s(&c["name"]);
            let installed = c["installed"].as_bool().unwrap_or(false);
            y = d.row(y, Mark::Icon(s(&c["icon"]), id), s(&c["title"]), s(&c["line"]), 0, String::new());
            if installed {
                d.action(top, "Open", format!("sel:{}", format!("{}/act:{}", here, id)), false);
            } else {
                d.action(top, "Get", format!("pick:get:{}", id), true);
            }
        }
    } else if page == "more" {
        title = String::from("More");
        y = d.section(y + 4, "The directory");
        y = d.para(16, y, w - 32, 13, pal().mute, "List yourself so that people can find you by your email.") + 4;
        let top = y;
        y = d.row(y, Mark::Plus, "List me", "By email and name", 0, String::from("pick:ask:list:Email/t,Name/t"));
        d.action(top, "List", String::from("pick:ask:list:Email/t,Name/t"), true);
        let top = y;
        y = d.row(y, Mark::Plus, "List me, unlisted", "Found by your email only", 0, String::from("pick:ask:list_unlisted:Email/t,Name/t"));
        d.action(top, "List", String::from("pick:ask:list_unlisted:Email/t,Name/t"), false);
        let top = y;
        y = d.row(y, Mark::Plus, "Unlist me", "Leave the directory", 0, String::from("pick:request:unlist"));
        d.action(top, "Unlist", String::from("pick:request:unlist"), false);
        y = d.section(y + 8, "Advanced");
        let top = y;
        y = d.row(y, Mark::Plus, "Trust a compiler", "By its key", 0, String::from("pick:ask:trust:Compiler key/k"));
        d.action(top, "Trust", String::from("pick:ask:trust:Compiler key/k"), false);
        let top = y;
        y = d.row(y, Mark::Plus, "Install from a file", "A certified program", 0, String::from("pick:ask:install:Name/k,File/t"));
        d.action(top, "Install", String::from("pick:ask:install:Name/k,File/t"), false);
        let top = y;
        y = d.row(y, Mark::Plus, "Get to know someone", "By their key, no friendship", 0, String::from("pick:ask:acquaint:Key/k"));
        d.action(top, "Ask", String::from("pick:ask:acquaint:Key/k"), false);
        let top = y;
        y = d.row(y, Mark::Plus, "Accept a device", "A bot: paste its link to befriend it", 0, String::from("pick:ask:vouch:Its link or key/k"));
        d.action(top, "Accept", String::from("pick:ask:vouch:Key/k"), false);
        let notes = world["home"]["notes"].as_array().cloned().unwrap_or_default();
        if !notes.is_empty() {
            y = d.section(y + 8, "Lately");
            for t in &notes {
                y = d.para(16, y + 4, w - 32, 13, pal().ink, s(t)) + 4;
            }
        }
    }

    if scrolls {
        let mut end = h;
        for o in &d.ops[si + 2..] {
            let b = match s(&o["op"]) {
                "rect" => n(&o["y"]) + n(&o["h"]),
                "circle" => n(&o["y"]) + n(&o["r"]),
                "text" => n(&o["y"]) + n(&o["size"]),
                "line" => n(&o["y1"]).max(n(&o["y2"])),
                _ => 0,
            };
            end = end.max(b);
        }
        end += 24;
        d.ops[si] = json!({"op": "scroll", "x": 0, "y": HEAD, "w": w, "h": foot - HEAD, "from": h, "to": end});
        d.ops[si + 1] = json!({"op": "rect", "x": 0, "y": h, "w": w, "h": end - h, "fill": pal().bg});
        d.ops.push(json!({"op": "end"}));
    }

    // An activity's page is the contract's own UI, header and all: no head of the shell's over it.
    if !scrolls {
        return finish(d, &all_tabs(&kept), tab, foot, w, waiting_all);
    }
    // The head: on a tab's start, a big title; deeper, a back arrow and what the
    // page is about.
    d.rect(0, 0, w, HEAD, pal().surf);
    let deeper = stack.len() > 1;
    let mut x = 16;
    if deeper {
        d.text(26, HEAD / 2, 26, pal().ink, "‹");
        d.hit(0, 0, 52, HEAD, format!("sel:{}", up));
        x = 52;
    } else {
        d.line(0, HEAD, w, HEAD);
    }
    if let Some((g, id, person)) = &mark {
        if *person {
            d.avatar(x + 20, HEAD / 2, 19, g, id);
        } else {
            d.round(x, HEAD / 2 - 19, 38, 38, 10, colour(id));
            d.text(x + 19, HEAD / 2, 20, "#ffffff", g);
        }
        x += 50;
    }
    if subtitle.is_empty() {
        d.bold(x, HEAD / 2, if deeper { 19 } else { 24 }, pal().ink, &title);
    } else {
        d.bold(x, HEAD / 2 - 9, 18, pal().ink, &title);
        d.left(x, HEAD / 2 + 13, 13, pal().mute, &subtitle);
    }
    if deeper {
        d.line(0, HEAD, w, HEAD);
    }
    finish(d, &all_tabs(&kept), tab, foot, w, waiting_all)
}

fn all_tabs(kept: &[String]) -> Vec<String> {
    core::iter::once(String::from("home"))
        .chain(kept.iter().cloned())
        .chain(core::iter::once(String::from("settings")))
        .collect()
}

/// The bar at the foot: Home, the tabs kept and Settings, the one she is on marked, a dot where something waits.
fn finish(mut d: Draw, all: &[String], tab: &str, foot: i64, w: i64, waiting_all: i64) -> Shell {
    d.rect(0, foot, w, BAR, pal().surf);
    d.line(0, foot, w, foot);
    let tw = w / all.len() as i64;
    for (k, t) in all.iter().enumerate() {
        let x = k as i64 * tw;
        let on = t == tab;
        d.text(x + tw / 2, foot + 22, 20, pal().ink, tab_glyph(t));
        d.text(x + tw / 2, foot + 46, 12, if on { pal().acc } else { pal().mute }, tab_title(t));
        if t != "home" && waiting_all > 0 && (t == "activities" || t == "contracts") {
            d.circle(x + tw / 2 + 14, foot + 12, 5, pal().red);
        }
        d.hit(x, foot, tw, BAR, format!("sel:{}", t));
    }
    Shell { ops: d.ops, hits: d.hits }
}

/// What the super-app's program asks of the person, each question with its answers, and the persons she may
/// befriend, each with Befriend: drawn where she is, on Home and on Add someone, so that she answers where she sees
/// it.  The y after them.
fn asking(d: &mut Draw, mut y: i64, w: i64, hm: &Value) -> i64 {
    // A device she accepted by its link asks nothing of her: her choice answered it (the joining rows, below).
    let joined: Vec<String> = hm["joining"].as_array().map(|v| v.iter().map(|p| s(&p["id"]).to_string()).collect()).unwrap_or_default();
    let asks: Vec<Value> = hm["asks"].as_array().cloned().unwrap_or_default().into_iter().filter(|a| !joined.contains(&s(&a["who"]).to_string())).collect();
    if !asks.is_empty() {
        y = d.section(y + 4, "Asking you");
        for a in &asks {
            let who = s(&a["who"]);
            let top = y;
            d.rect(0, y, w, 8, pal().surf);
            d.avatar(40, y + 32, 22, s(&a["name"]), who);
            let yy = d.para(76, y + 22, w - 92, 15, pal().ink, s(&a["text"]));
            let by = yy.max(y + 58) + 4;
            d.rect(0, y + 8, w, by + 48 - y - 8, pal().surf);
            d.avatar(40, y + 32, 22, s(&a["name"]), who);
            d.para(76, y + 22, w - 92, 15, pal().ink, s(&a["text"]));
            let answers: Vec<&str> = a["answers"].as_array().map(|v| v.iter().map(s).collect()).unwrap_or_default();
            let mut x = 76;
            for (k, ans) in answers.iter().enumerate() {
                let label = match *ans { "yes" => "Yes", "no" => "No", other => other };
                let pw = 24 + label.chars().count() as i64 * 9;
                d.round(x, by, pw.max(72), 34, 17, if k == 0 { pal().acc } else { pal().surf2 });
                d.text(x + pw.max(72) / 2, by + 17, 14, if k == 0 { pal().on_acc } else { pal().ink }, label);
                d.hit(x, by - 4, pw.max(72), 42, format!("pick:answer:{}:{}", s(&a["cid"]), ans));
                x += pw.max(72) + 10;
            }
            y = by + 48;
            d.line(76, y, w, y);
            let _ = top;
        }
    }
    // The devices she accepted by their link, until each is her friend: where each stands, and Try again where
    // it could not be reached.
    let joining = hm["joining"].as_array().cloned().unwrap_or_default();
    if !joining.is_empty() {
        y = d.section(y + 8, "Getting connected");
        for p in &joining {
            let top = y;
            let id = s(&p["id"]);
            y = d.row(y, Mark::Person(s(&p["name"]), id), s(&p["name"]), s(&p["line"]), 0, String::new());
            if s(&p["state"]) == "unreachable" {
                d.action(top, "Try again", format!("pick:retry:{}", id), true);
            }
        }
    }
    // The persons she knows and may befriend: met nearby, or come to know by a link or a key; the devices she
    // accepted by their link are befriended by that choice, and shown above.
    let linked: Vec<String> = joining.iter().map(|p| s(&p["id"]).to_string()).collect();
    let nearby: Vec<Value> = hm["nearby"].as_array().cloned().unwrap_or_default().into_iter().filter(|p| !linked.contains(&s(&p["id"]).to_string())).collect();
    if !nearby.is_empty() {
        y = d.section(y + 8, "Ready to befriend");
        for p in &nearby {
            let top = y;
            y = d.row(y, Mark::Person(s(&p["name"]), s(&p["id"])), s(&p["name"]), "You know each other", 0, String::new());
            d.action(top, "Befriend", format!("pick:answer:{}:befriend", s(&p["cid"])), true);
        }
    }
    y
}
