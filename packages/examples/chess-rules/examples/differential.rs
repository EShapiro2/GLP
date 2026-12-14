//! Prints cases of the rules, each a function, its arguments and the value
//! these rules give, for tool/chess_differential.py to put to the chess
//! rules in GLP (programs/gce/chess/Chess-functions.glp at the commit it
//! names) and compare: random games played to their end, and positions made
//! to reach the draws and mates random play seldom reaches.
//! Usage: cargo run --example differential -- <games> <seed>
use chess_rules::*;

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
}

fn q(s: &str) -> String {
    format!("'{}'", s)
}

fn cases(p: &Position, rng: &mut Rng, out: &mut Vec<String>) -> Vec<Move> {
    let t = text_of(p);
    out.push(format!("side\t{}\t{}", q(&t), p.side));
    out.push(format!("mate\t{}\t{}", q(&t), mate(p) as i64));
    out.push(format!("draw\t{}\t{}", q(&t), draw(p) as i64));
    out.push(format!("autodraw\t{}\t{}", q(&t), autodraw(p) as i64));
    out.push(format!("mature\t{}\t{}", q(&t), (p.plies > 1) as i64));
    out.push(format!("plies\t{}\t{}", q(&t), p.plies));
    let mut moves = Vec::new();
    for f in 0..64 {
        for to in 0..64 {
            for k in [0, 2, 3, 4, 5] {
                let m = Move { from: f, to, promotion: k };
                if legal(&m, p) {
                    moves.push(m);
                }
            }
        }
    }
    for m in &moves {
        out.push(format!("legal\t{}\t{}\t1", q(&move_text(m)), q(&t)));
    }
    for _ in 0..12 {
        let m = Move { from: rng.below(66) as i64 - 1, to: rng.below(66) as i64 - 1, promotion: [0, 0, 0, 1, 2, 5, 6][rng.below(7)] };
        out.push(format!("legal\t{}\t{}\t{}", q(&move_text(&m)), q(&t), legal(&m, p) as i64));
    }
    moves
}

fn main() {
    let a: Vec<String> = std::env::args().collect();
    let games: usize = a.get(1).map(|s| s.parse().unwrap()).unwrap_or(5);
    let mut rng = Rng(a.get(2).map(|s| s.parse().unwrap()).unwrap_or(7) | 1);
    let mut out = Vec::new();
    out.push(format!("first\t{}", q(&text_of(&first()))));
    for _ in 0..games {
        let mut p = first();
        for _ in 0..300 {
            let moves = cases(&p, &mut rng, &mut out);
            if moves.is_empty() || autodraw(&p) {
                break;
            }
            let m = moves[rng.below(moves.len())];
            let n = after(&m, &p).unwrap();
            out.push(format!("after\t{}\t{}\t{}", q(&move_text(&m)), q(&text_of(&p)), q(&text_of(&n))));
            if rng.below(8) == 0 {
                out.push(format!("follows\t{}\t{}\t1", q(&text_of(&n)), q(&text_of(&p))));
                out.push(format!("follows\t{}\t{}\t{}", q(&text_of(&p)), q(&text_of(&n)), follows(&n, &text_of(&p)) as i64));
            }
            p = n;
        }
    }
    // Made positions: the knights back and forth (repetition), the move
    // counters near the fifty- and seventy-five-move lines, a stalemate, a
    // fool's mate, the kings alone, castling and en passant.
    let mut p = first();
    for _ in 0..3 {
        for (f, t) in [(6, 21), (62, 45), (21, 6), (45, 62)] {
            p = after(&Move { from: f, to: t, promotion: 0 }, &p).unwrap();
            cases(&p, &mut rng, &mut out);
        }
    }
    for h in [98, 99, 100, 101, 148, 149, 150, 151] {
        let mut x = first();
        x.half = h;
        cases(&x, &mut rng, &mut out);
    }
    let mut stale = first();
    stale.cells = vec![0; 64];
    stale.cells[56] = 26; // black king a8
    stale.cells[42] = 15; // white queen c6
    stale.cells[0] = 16;
    stale.side = 2;
    cases(&stale, &mut rng, &mut out);
    let mut fool = first();
    for (f, t) in [(13, 21), (52, 36), (14, 30), (59, 31)] {
        fool = after(&Move { from: f, to: t, promotion: 0 }, &fool).unwrap();
    }
    cases(&fool, &mut rng, &mut out);
    let mut kings = first();
    kings.cells = vec![0; 64];
    kings.cells[4] = 16;
    kings.cells[60] = 26;
    cases(&kings, &mut rng, &mut out);
    kings.cells[10] = 13;
    cases(&kings, &mut rng, &mut out);
    kings.cells[11] = 12;
    cases(&kings, &mut rng, &mut out);
    let mut c = first();
    for x in [1, 2, 3, 5, 6, 57, 58, 59, 61, 62] {
        c.cells[x] = 0;
    }
    cases(&c, &mut rng, &mut out);
    c.side = 2;
    cases(&c, &mut rng, &mut out);
    let mut e = first();
    for (f, t) in [(12, 28), (48, 40), (28, 36), (51, 35)] {
        e = after(&Move { from: f, to: t, promotion: 0 }, &e).unwrap();
    }
    cases(&e, &mut rng, &mut out);
    let mut pr = first();
    pr.cells = vec![0; 64];
    pr.cells[4] = 16;
    pr.cells[63] = 26;
    pr.cells[49] = 11;
    pr.cells[57] = 22;
    cases(&pr, &mut rng, &mut out);
    for s in ["nothing", "pos([1, 2], 1, cas(1, 1, 1, 1), -1, 0, [], 0)", "pos(x)", "mv(1, 2)", "pos", "pos([], 1, cas(1, 1, 1, 1), -1, 0, [], 0)"] {
        let side = position(s).map(|p| p.side).unwrap_or(0);
        let ok = position(s).map(|p| legal(&Move { from: 12, to: 28, promotion: 0 }, &p) as i64).unwrap_or(0);
        out.push(format!("side\t{}\t{}", q(s), side));
        out.push(format!("legal\t'mv(12, 28, 0)'\t{}\t{}", q(s), ok));
    }
    for l in out {
        println!("{}", l);
    }
}
