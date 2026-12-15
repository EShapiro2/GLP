//! The standard UI package: the general renderer as a UI package.  It draws
//! one screen of an app --- its title, its facts, the values the screen shows
//! (each in a slot, which the UI package its type names draws) and its
//! actions --- and its settings are the app's UI style, one sentence a line,
//! as the UI layer writes it:
//!   COLOR IS PAPER.  (or NIGHT)
//!   X IS CALLED "label".   X IS PRIMARY.   X IS IN THE MENU.
//! A tap on an action whose fields are all chosen picks it; a tap on a slot is
//! handed to the slot's UI package by the host.  Buttons are widgets the host
//! draws natively, with the phone's own text, focus and accessibility.
//!
//! It also draws the Grassroots App's own screens, the shell around the apps
//! (shell.rs): a value of kind "shell"; and a mini-app's screens inside it, in
//! the same look (app.rs): a value of kind "app".
#![no_std]
extern crate alloc;

use alloc::format;
use alloc::string::String;
use alloc::vec::Vec;
use gpm_rt::{text, Out};
use serde_json::{json, Value};

mod app;
mod shell;

struct Style {
    night: bool,
    called: Vec<(String, String)>,
    primary: Vec<String>,
    menu: Vec<String>,
}

fn style(s: &str) -> Style {
    let mut st = Style { night: false, called: Vec::new(), primary: Vec::new(), menu: Vec::new() };
    for line in s.lines() {
        let l = line.trim().trim_end_matches('.');
        if l == "COLOR IS NIGHT" {
            st.night = true;
        } else if let Some((x, lab)) = l.split_once(" IS CALLED ") {
            st.called.push((String::from(x), String::from(lab.trim_matches('"'))));
        } else if let Some(x) = l.strip_suffix(" IS PRIMARY") {
            st.primary.push(String::from(x));
        } else if let Some(x) = l.strip_suffix(" IS IN THE MENU") {
            st.menu.push(String::from(x));
        }
    }
    st
}

struct Btn {
    id: String,
    label: String,
    ready: bool,
    primary: bool,
    x: i64,
    y: i64,
    w: i64,
    h: i64,
}

struct Layout {
    ops: Vec<Value>,
    buttons: Vec<Btn>,
    slots: Vec<(i64, i64, i64)>,
    menu_button: (i64, i64, i64, i64),
}

fn chosen<'a>(sel: &'a str, field: &str) -> Option<&'a str> {
    sel.split(';').find_map(|kv| kv.split_once('=').filter(|(k, _)| *k == field).map(|(_, v)| v))
}

fn layout(screen: &Value, sel: &str, st: &Style, w: i64, h: i64) -> Layout {
    let (paper, ink, bar, accent, soft) = if st.night {
        ("#1e1e1e", "#f0f0f0", "#2b2b2b", "#6ea8ff", "#3a3a3a")
    } else {
        ("#fafafa", "#202020", "#ffffff", "#2f6fdb", "#e8e8e8")
    };
    let mut ops = Vec::new();
    ops.push(json!({"op": "rect", "x": 0, "y": 0, "w": w, "h": h, "fill": paper}));
    ops.push(json!({"op": "rect", "x": 0, "y": 0, "w": w, "h": 56, "fill": bar}));
    ops.push(json!({"op": "line", "x1": 0, "y1": 56, "x2": w, "y2": 56, "stroke": soft, "width": 1}));
    let title = screen["title"].as_str().unwrap_or("");
    ops.push(json!({"op": "text", "x": w / 2, "y": 28, "size": 18, "fill": ink, "text": title}));
    let menu_open = sel.split(';').any(|p| p == "menu");
    let menu_button = (w - 52, 8, 44, 40);
    ops.push(json!({"op": "button", "id": "menu", "label": "⋯", "x": menu_button.0, "y": menu_button.1,
                    "w": menu_button.2, "h": menu_button.3, "primary": 0, "enabled": 1}));
    let mut y = 80;
    if let Some(fs) = screen["facts"].as_array() {
        for f in fs {
            ops.push(json!({"op": "text", "x": w / 2, "y": y, "size": 15, "fill": ink, "text": f.as_str().unwrap_or("")}));
            y += 24;
        }
    }
    let mut slots = Vec::new();
    if let Some(ss) = screen["slots"].as_array() {
        for (i, _) in ss.iter().enumerate() {
            let side = (w - 48).min(h / 2);
            let x = (w - side) / 2;
            ops.push(json!({"op": "slot", "index": i, "x": x, "y": y + 8, "w": side, "h": side}));
            slots.push((x, y + 8, side));
            y += side + 24;
        }
    }
    let mut buttons = Vec::new();
    let mut menu_items = Vec::new();
    if let Some(acts) = screen["actions"].as_array() {
        for a in acts {
            let id = String::from(a["id"].as_str().unwrap_or(""));
            let name = String::from(a["label"].as_str().unwrap_or(""));
            let label = st.called.iter().find(|(x, _)| *x == name).map(|(_, l)| l.clone()).unwrap_or(name.clone());
            let fields: Vec<&str> = a["fields"].as_array().map(|v| v.iter().filter_map(|f| f.as_str()).collect()).unwrap_or_default();
            let values: Vec<String> = fields.iter().filter_map(|f| chosen(sel, f).map(|v| format!("{} {}", f, v))).collect();
            let ready = values.len() == fields.len();
            let shown = if fields.is_empty() || !ready { label } else { format!("{} ({})", label, values.join(", ")) };
            let b = Btn { id, label: shown, ready, primary: st.primary.contains(&name), x: 0, y: 0, w: 0, h: 0 };
            if st.menu.contains(&name) { menu_items.push(b) } else { buttons.push(b) }
        }
    }
    // The primary action at the foot, the others as rows above it.
    let mut foot = h - 76;
    for b in buttons.iter_mut().filter(|b| b.primary) {
        *b = Btn { x: 24, y: foot, w: w - 48, h: 52, ..core::mem::replace(b, Btn { id: String::new(), label: String::new(), ready: false, primary: true, x: 0, y: 0, w: 0, h: 0 }) };
        foot -= 64;
    }
    let mut row = y + 4;
    for b in buttons.iter_mut().filter(|b| !b.primary) {
        b.x = 24;
        b.y = row;
        b.w = w - 48;
        b.h = 44;
        row += 52;
    }
    if menu_open {
        let mut my = 60;
        ops.push(json!({"op": "rect", "x": w - 220, "y": 56, "w": 212, "h": (menu_items.len() as i64) * 48 + 8, "fill": bar}));
        for b in menu_items.iter_mut() {
            b.x = w - 216;
            b.y = my;
            b.w = 204;
            b.h = 44;
            my += 48;
        }
        buttons.extend(menu_items);
    }
    for b in &buttons {
        ops.push(json!({"op": "button", "id": b.id, "label": b.label, "x": b.x, "y": b.y, "w": b.w, "h": b.h,
                        "primary": if b.primary { 1 } else { 0 }, "enabled": if b.ready { 1 } else { 0 }}));
    }
    let _ = accent;
    Layout { ops, buttons, slots, menu_button }
}

fn screen_of(vp: i32, vl: i32) -> Value {
    serde_json::from_str(text(vp, vl)).unwrap_or(Value::Null)
}

#[no_mangle]
pub extern "C" fn ui_draw(vp: i32, vl: i32, sp: i32, sl: i32, cp: i32, cl: i32, w: i32, h: i32) -> i64 {
    let v = screen_of(vp, vl);
    if v["kind"] == "shell" || v["kind"] == "app" {
        let sh = if v["kind"] == "app" {
            app::layout(&v, text(cp, cl), w as i64, h as i64)
        } else {
            shell::layout(&v, text(sp, sl), text(cp, cl), w as i64, h as i64)
        };
        let mut o = Out::new(1024);
        o.push(&serde_json::to_string(&Value::Array(sh.ops)).unwrap_or_default());
        return o.give();
    }
    let l = layout(&screen_of(vp, vl), text(sp, sl), &style(text(cp, cl)), w as i64, h as i64);
    let mut o = Out::new(1024);
    o.push(&serde_json::to_string(&Value::Array(l.ops)).unwrap_or_default());
    o.give()
}

/// A tap: on the menu button, open or close the menu; on a slot, `slot:` the
/// slot's index and the point within it, for the host to hand to the slot's
/// UI package; on an action whose fields are chosen, pick it.
#[no_mangle]
pub extern "C" fn ui_tap(vp: i32, vl: i32, sp: i32, sl: i32, cp: i32, cl: i32, w: i32, h: i32, x: i32, y: i32) -> i64 {
    let sel = text(sp, sl);
    let v = screen_of(vp, vl);
    if v["kind"] == "shell" || v["kind"] == "app" {
        let sh = if v["kind"] == "app" {
            app::layout(&v, text(cp, cl), w as i64, h as i64)
        } else {
            shell::layout(&v, sel, text(cp, cl), w as i64, h as i64)
        };
        let mut o = Out::new(256);
        if let Some(does) = sh.tap(x as i64, y as i64) {
            o.push(does);
        }
        return o.give();
    }
    let l = layout(&v, sel, &style(text(cp, cl)), w as i64, h as i64);
    let (x, y) = (x as i64, y as i64);
    let mut o = Out::new(64);
    let inside = |bx: i64, by: i64, bw: i64, bh: i64| x >= bx && x < bx + bw && y >= by && y < by + bh;
    let (mx, my, mw, mh) = l.menu_button;
    if inside(mx, my, mw, mh) {
        let open = sel.split(';').any(|p| p == "menu");
        let rest: Vec<&str> = sel.split(';').filter(|p| *p != "menu" && !p.is_empty()).collect();
        let mut s = rest.join(";");
        if !open {
            if !s.is_empty() { s.push(';'); }
            s.push_str("menu");
        }
        o.push("sel:");
        o.push(&s);
        return o.give();
    }
    for b in &l.buttons {
        if inside(b.x, b.y, b.w, b.h) {
            if b.ready {
                o.push("pick:");
                o.push(&b.id);
            }
            return o.give();
        }
    }
    for (i, (sx, sy, side)) in l.slots.iter().enumerate() {
        if inside(*sx, *sy, *side, *side) {
            o.push(&format!("slot:{}:{}:{}:{}", i, x - sx, y - sy, side));
            return o.give();
        }
    }
    o.give()
}
