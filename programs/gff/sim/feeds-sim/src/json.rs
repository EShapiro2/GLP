//! A small JSON writer for the results (no serde: the crate stays standard library only).  Keys keep the order
//! they are given in; counts stay integers; floats are written so that a reader gets the same float back.

use std::fmt::Write;

#[derive(Clone)]
pub enum J {
    Null,
    Bool(bool),
    Int(i64),
    F(f64),
    S(String),
    A(Vec<J>),
    O(Vec<(String, J)>),
    /// Already written JSON (a long list of numbers, say), put in as it is.
    Raw(String),
}

impl J {
    pub fn obj(kv: Vec<(&str, J)>) -> J {
        J::O(kv.into_iter().map(|(k, v)| (k.to_string(), v)).collect())
    }

    pub fn to_string(&self) -> String {
        let mut s = String::new();
        self.write(&mut s);
        s
    }

    pub fn write(&self, out: &mut String) {
        match self {
            J::Null => out.push_str("null"),
            J::Raw(r) => out.push_str(r),
            J::Bool(b) => out.push_str(if *b { "true" } else { "false" }),
            J::Int(i) => write!(out, "{}", i).unwrap(),
            J::F(f) if f.is_finite() => write!(out, "{:?}", f).unwrap(),
            J::F(_) => out.push_str("null"),
            J::S(s) => {
                out.push('"');
                for c in s.chars() {
                    match c {
                        '"' => out.push_str("\\\""),
                        '\\' => out.push_str("\\\\"),
                        '\n' => out.push_str("\\n"),
                        c => out.push(c),
                    }
                }
                out.push('"');
            }
            J::A(v) => {
                out.push('[');
                for (i, x) in v.iter().enumerate() {
                    if i > 0 {
                        out.push(',');
                    }
                    x.write(out);
                }
                out.push(']');
            }
            J::O(kv) => {
                out.push('{');
                for (i, (k, v)) in kv.iter().enumerate() {
                    if i > 0 {
                        out.push(',');
                    }
                    J::S(k.clone()).write(out);
                    out.push(':');
                    v.write(out);
                }
                out.push('}');
            }
        }
    }
}

impl From<usize> for J {
    fn from(x: usize) -> J {
        J::Int(x as i64)
    }
}
impl From<u64> for J {
    fn from(x: u64) -> J {
        J::Int(x as i64)
    }
}
impl From<u32> for J {
    fn from(x: u32) -> J {
        J::Int(x as i64)
    }
}
impl From<f64> for J {
    fn from(x: f64) -> J {
        J::F(x)
    }
}
impl From<&str> for J {
    fn from(x: &str) -> J {
        J::S(x.to_string())
    }
}
impl From<bool> for J {
    fn from(x: bool) -> J {
        J::Bool(x)
    }
}

/// count, mean, median, p90 and max of a list of counts.
pub fn summary(mut xs: Vec<u32>) -> J {
    if xs.is_empty() {
        return J::obj(vec![("count", 0usize.into())]);
    }
    xs.sort_unstable();
    let n = xs.len();
    let mean = xs.iter().map(|&x| x as u64).sum::<u64>() as f64 / n as f64;
    J::obj(vec![
        ("count", n.into()),
        ("mean", mean.into()),
        ("median", xs[n / 2].into()),
        ("p90", xs[(n * 9 / 10).min(n - 1)].into()),
        ("max", xs[n - 1].into()),
    ])
}

/// A list of counts as a JSON array, written straight to a string (a million numbers without a million `J`s).
pub fn int_list(xs: &[u32]) -> J {
    let mut s = String::with_capacity(xs.len() * 3 + 2);
    s.push('[');
    for (i, x) in xs.iter().enumerate() {
        if i > 0 {
            s.push(',');
        }
        write!(s, "{}", x).unwrap();
    }
    s.push(']');
    J::Raw(s)
}
