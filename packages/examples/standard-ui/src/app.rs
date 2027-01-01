//! A mini-app's screen, as the standard UI package draws it: the same head,
//! rows, colours and buttons as the Grassroots App's own screens (shell.rs), so
//! that an app inside the super-app looks like the rest of it.  The host reads
//! the screen off the app's UI description and the person's state; this draws it.
//!
//! The value:
//!   {"kind": "app", "title", "sub", "mark": {"name", "id"} or null,
//!    "back": <pick> or null, "help": <pick> or null, "open": true,
//!    "blocks": [ {"t": "picture"}       a value drawn by its own UI package: a slot, a square and a line above it
//!              | {"t": "chips", "items": [text]}
//!              | {"t": "section", "text"}
//!              | {"t": "row", "title", "sub", "id", "badge", "does"}
//!              | {"t": "text", "text"}
//!              | {"t": "talk", "text", "mine"}
//!              | {"t": "ask", "text", "lines": [text], "answers": [{"label", "does"}], "answered"}
//!              | {"t": "hint", "text", "label", "does"}
//!              | {"t": "group", "title", "rows": [{"label", "does", "ends"}]} ],
//!    "primary": [{"label", "does"}], "notes": [{"text", "bad"}]}
//! A tap picks the `does` of what it is on (`pick:<does>`); the k-th picture is slot k.
use alloc::format;
use alloc::string::String;
use alloc::vec::Vec;
use serde_json::{json, Value};

use crate::shell::{colours, n, pal, s, Draw, Mark, Shell, HEAD, PAL, ROW};

/// The text cut to fit [width] at [size], with an ellipsis where it is cut.
fn fit(t: &str, width: i64, size: i64) -> String {
    let most = ((width * 100) / (size * 58)).max(4) as usize;
    if t.chars().count() <= most {
        return String::from(t);
    }
    let cut: String = t.chars().take(most - 1).collect();
    format!("{}…", cut.trim_end())
}

fn pill_w(label: &str, size: i64) -> i64 {
    28 + label.chars().count() as i64 * size * 58 / 100
}

pub fn layout(v: &Value, settings: &str, w: i64, h: i64) -> Shell {
    unsafe {
        *core::ptr::addr_of_mut!(PAL) = colours(settings);
    }
    let mut d = Draw { ops: Vec::new(), hits: Vec::new(), w };
    let open = v["open"].as_bool().unwrap_or(true);
    d.rect(0, 0, w, h, pal().bg);

    // The foot: the notes, then the big buttons, sharing the width.
    let primary = v["primary"].as_array().cloned().unwrap_or_default();
    let notes = v["notes"].as_array().cloned().unwrap_or_default();
    let mut foot = h;
    if !primary.is_empty() {
        foot -= 76;
    }
    foot -= notes.len() as i64 * 44;
    let foot_top = foot;

    // The page between the head and the foot scrolls: drawn from h on, seen through the window.
    let si = d.ops.len();
    d.ops.push(Value::Null);
    d.ops.push(Value::Null);
    let mut y = h + 4;
    let mut pictures = 0;
    let inner = w - 32;
    for b in v["blocks"].as_array().cloned().unwrap_or_default() {
        match s(&b["t"]) {
            "picture" => {
                // A square and a line above it (a board and who is to move), as wide as fits the window.
                let side = (w - 24).min(foot_top - HEAD - 56).max(120);
                let x = (w - side) / 2;
                d.ops.push(json!({"op": "slot", "index": pictures, "x": x, "y": y + 4, "w": side, "h": side + 32}));
                pictures += 1;
                y += side + 32 + 12;
            }
            "chips" => {
                let mut x = 16;
                y += 10;
                for it in b["items"].as_array().cloned().unwrap_or_default() {
                    let t = s(&it);
                    let pw = pill_w(t, 12);
                    if x + pw > w - 16 && x > 16 {
                        x = 16;
                        y += 34;
                    }
                    d.round(x, y, pw, 26, 13, pal().surf2);
                    d.text(x + pw / 2, y + 13, 12, pal().acc, t);
                    x += pw + 6;
                }
                y += 34;
            }
            "section" => {
                y = d.section(y + 6, s(&b["text"]));
            }
            "row" => {
                let title = s(&b["title"]);
                let id = s(&b["id"]);
                let sub = fit(s(&b["sub"]), w - 76 - 48, 13);
                let does = s(&b["does"]);
                let top = y;
                y = d.row(y, Mark::Person(title, if id.is_empty() { title } else { id }), &fit(title, w - 76 - 48, 16), &sub, n(&b["badge"]), format!("pick:{}", does));
                if n(&b["badge"]) == 0 && !does.is_empty() {
                    d.text(w - 24, top + ROW / 2, 22, pal().mute, "›");
                }
            }
            "text" => {
                y = d.para(16, y + 12, inner, 13, pal().mute, s(&b["text"])) + 4;
            }
            "talk" => {
                let mine = b["mine"].as_bool().unwrap_or(false);
                let t = s(&b["text"]);
                let bw = (pill_w(t, 14) + 8).min(w * 3 / 4);
                let lines = ((t.chars().count() as i64 * 14 * 58 / 100) / (bw - 28)).max(0) + 1;
                let bh = 16 + lines * 21;
                let x = if mine { w - bw - 12 } else { 12 };
                d.round(x, y + 4, bw, bh, 16, if mine { pal().acc } else { pal().surf });
                d.para(x + 14, y + 4 + 18, bw - 28, 14, if mine { pal().on_acc } else { pal().ink }, t);
                y += bh + 10;
            }
            "ask" => {
                // A question put to the person: its sentence, its lines, and her answers.
                let top = y + 8;
                let ops0 = d.ops.len();
                d.ops.push(Value::Null);
                let mut yy = d.para(30, top + 22, w - 60, 16, pal().ink, s(&b["text"]));
                for l in b["lines"].as_array().cloned().unwrap_or_default() {
                    yy = d.para(30, yy + 2, w - 60, 13, pal().mute, s(&l));
                }
                let answers = b["answers"].as_array().cloned().unwrap_or_default();
                if answers.is_empty() {
                    yy = d.para(30, yy + 4, w - 60, 13, pal().acc, s(&b["answered"]));
                } else {
                    let mut x = 30;
                    yy += 6;
                    for (k, a) in answers.iter().enumerate() {
                        let label = s(&a["label"]);
                        let pw = pill_w(label, 14).max(84);
                        let filled = k == 0;
                        d.round(x, yy, pw, 38, 19, if filled { pal().acc } else { pal().surf2 });
                        d.text(x + pw / 2, yy + 19, 14, if filled { pal().on_acc } else { pal().ink }, label);
                        if open {
                            d.hit(x, yy - 4, pw, 46, format!("pick:{}", s(&a["does"])));
                        }
                        x += pw + 10;
                    }
                    yy += 50;
                }
                d.ops[ops0] = json!({"op": "rect", "x": 16, "y": top, "w": w - 32, "h": yy - top, "r": 16, "fill": pal().surf});
                y = yy + 4;
            }
            "hint" => {
                // What stands in the way of an important action, and the first step towards it.
                let top = y + 8;
                let ops0 = d.ops.len();
                d.ops.push(Value::Null);
                let mut yy = d.para(30, top + 20, w - 60, 13, pal().ink, s(&b["text"]));
                let label = s(&b["label"]);
                if !label.is_empty() {
                    let pw = pill_w(label, 13);
                    d.round(30, yy + 2, pw, 34, 17, pal().acc);
                    d.text(30 + pw / 2, yy + 19, 13, pal().on_acc, label);
                    if open {
                        d.hit(30, yy - 2, pw, 42, format!("pick:{}", s(&b["does"])));
                    }
                    yy += 44;
                }
                d.ops[ops0] = json!({"op": "rect", "x": 16, "y": top, "w": w - 32, "h": yy - top, "r": 16, "fill": pal().surf2});
                y = yy + 4;
            }
            "group" => {
                let title = s(&b["title"]);
                y = if title.is_empty() { y + 12 } else { d.section(y + 6, title) };
                let rows = b["rows"].as_array().cloned().unwrap_or_default();
                let top = y;
                d.round(16, top, w - 32, rows.len() as i64 * 52, 16, pal().surf);
                for (k, r) in rows.iter().enumerate() {
                    let ry = top + k as i64 * 52;
                    if k > 0 {
                        d.line(32, ry, w - 32, ry);
                    }
                    let ends = r["ends"].as_bool().unwrap_or(false);
                    let ink = if !open { pal().mute } else if ends { pal().red } else { pal().ink };
                    d.left(32, ry + 26, 15, ink, &fit(s(&r["label"]), w - 100, 15));
                    d.text(w - 40, ry + 26, 22, pal().mute, "›");
                    if open {
                        d.hit(16, ry, w - 32, 52, format!("pick:{}", s(&r["does"])));
                    }
                }
                y = top + rows.len() as i64 * 52;
            }
            _ => {}
        }
    }
    // The region's end, and its background.
    let mut end = h;
    for o in &d.ops[si + 2..] {
        let bottom = match s(&o["op"]) {
            "rect" | "slot" => n(&o["y"]) + n(&o["h"]),
            "circle" => n(&o["y"]) + n(&o["r"]),
            "text" => n(&o["y"]) + n(&o["size"]),
            "line" => n(&o["y1"]).max(n(&o["y2"])),
            _ => 0,
        };
        end = end.max(bottom);
    }
    end += 24;
    d.ops[si] = json!({"op": "scroll", "x": 0, "y": HEAD, "w": w, "h": foot_top - HEAD, "from": h, "to": end});
    d.ops[si + 1] = json!({"op": "rect", "x": 0, "y": h, "w": w, "h": end - h, "fill": pal().bg});
    d.ops.push(json!({"op": "end"}));

    // The head: back, what the screen is about, its line, help.
    d.rect(0, 0, w, HEAD, pal().surf);
    d.line(0, HEAD, w, HEAD);
    let mut x = 16;
    let back = s(&v["back"]);
    if !back.is_empty() {
        d.text(24, HEAD / 2, 26, pal().ink, "‹");
        d.hit(0, 0, 48, HEAD, format!("pick:{}", back));
        x = 48;
    }
    let mark = &v["mark"];
    if mark.is_object() {
        let name = s(&mark["name"]);
        d.avatar(x + 18, HEAD / 2, 18, name, if s(&mark["id"]).is_empty() { name } else { s(&mark["id"]) });
        x += 46;
    }
    let help = s(&v["help"]);
    let room = w - x - if help.is_empty() { 16 } else { 56 };
    let sub = s(&v["sub"]);
    if sub.is_empty() {
        d.bold(x, HEAD / 2, 19, pal().ink, &fit(s(&v["title"]), room, 19));
    } else {
        d.bold(x, HEAD / 2 - 10, 18, pal().ink, &fit(s(&v["title"]), room, 18));
        d.left(x, HEAD / 2 + 13, 12, pal().mute, &fit(sub, room, 12));
    }
    if !help.is_empty() {
        d.circle(w - 30, HEAD / 2, 14, pal().surf2);
        d.text(w - 30, HEAD / 2, 15, pal().mute, "?");
        d.hit(w - 56, 0, 56, HEAD, format!("pick:{}", help));
    }

    // The foot.
    let mut fy = foot_top;
    if !notes.is_empty() || !primary.is_empty() {
        d.rect(0, foot_top, w, h - foot_top, pal().bg);
    }
    for t in &notes {
        let bad = t["bad"].as_bool().unwrap_or(false);
        let txt = fit(s(&t["text"]), w - 64, 13);
        let pw = (pill_w(&txt, 13) + 8).min(w - 24);
        d.round((w - pw) / 2, fy + 6, pw, 34, 17, if bad { pal().red } else { "#323232" });
        d.text(w / 2, fy + 23, 13, "#ffffff", &txt);
        fy += 44;
    }
    if !primary.is_empty() {
        let k = primary.len() as i64;
        let gap = 10;
        let bw = (w - 32 - gap * (k - 1)) / k;
        for (i, p) in primary.iter().enumerate() {
            let bx = 16 + i as i64 * (bw + gap);
            let label = s(&p["label"]);
            d.round(bx, fy + 12, bw, 52, 26, if open { pal().acc } else { pal().surf2 });
            d.text(bx + bw / 2, fy + 38, 16, if open { pal().on_acc } else { pal().mute }, &fit(label, bw - 24, 16));
            if open {
                d.hit(bx, fy + 8, bw, 60, format!("pick:{}", s(&p["does"])));
            }
        }
    }
    Shell { ops: d.ops, hits: d.hits }
}
