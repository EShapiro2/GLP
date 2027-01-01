//! usage: dump_contract <record> <items>: the NAMES, PREDS and SCHEMAS lines of mesh_core.py's input file, as
//! contract::load compiles the record, to compare with the driver's (MESH_CORE_KEEP=1 keeps its input).
use mesh_core::contract;
use mesh_core::schema::{Arg, Atom};

fn atom(a: &Atom) -> String {
    let (ci, cop, ck) = a.count.map(|(i, o, k)| (i as i64, o, k)).unwrap_or((-1, 0, 0));
    let rest: Vec<String> = a.rest.iter().map(|r| match r {
        Arg::Wild => "0 0".to_string(),
        Arg::Var(v) => format!("1 {}", v),
        Arg::Const(c) => format!("2 {}", c),
    }).collect();
    format!("{} {} {} {} {} {} {} {} {}", a.pred, a.neg as u8, a.first, ci, cop, ck, a.never as u8, rest.len(), rest.join(" "))
}

fn atoms(xs: &[Atom]) -> String {
    format!("{} {}", xs.len(), xs.iter().map(atom).collect::<Vec<_>>().join(" "))
}

fn main() {
    let a: Vec<String> = std::env::args().collect();
    let (c, _) = contract::load(&a[1], a[2].parse().unwrap());
    println!("NAMES {} {}", c.names.names.len(), c.names.names.join(" "));
    println!("PREDS {} {}", c.preds.len(), c.preds.join(" "));
    println!("SCHEMAS {}", c.schemas.len());
    for s in &c.schemas {
        let parts: Vec<String> = s.parts.iter().map(|(r, xs)| format!("{} {}", r, atoms(xs))).collect();
        let mut head = vec![s.name.clone(), (s.guarded as u8).to_string(), s.vars.len().to_string()];
        head.extend(s.vars.iter().cloned());
        head.push(s.init.to_string());
        head.push(s.participants.len().to_string());
        head.extend(s.participants.iter().map(|x| x.to_string()));
        head.push(s.item_var.map(|x| x as i64).unwrap_or(-1).to_string());
        head.push(s.alice_var.map(|x| x as i64).unwrap_or(-1).to_string());
        head.push(s.tell_vars.len().to_string());
        head.extend(s.tell_vars.iter().map(|x| x.to_string()));
        head.push(s.apart.len().to_string());
        head.extend(s.apart.iter().flat_map(|(x, y)| [x.to_string(), y.to_string()]));
        println!("{} {} {} {} {} {} {}", head.join(" "), atoms(&s.removes), atoms(&s.adds), atoms(&s.binders),
                 atoms(&s.checks), s.parts.len(), parts.join(" "));
    }
}
