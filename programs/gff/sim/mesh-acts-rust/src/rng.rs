//! Python's `random.Random`, exactly (CPython's `_randommodule.c` and `random.py`): the Mersenne Twister and the
//! methods the model draws with.  Started from the state `random.getstate()` gives, a `PyRandom` draws the same
//! numbers as the Python object would.

#[derive(Clone)]
pub struct PyRandom {
    mt: [u32; 624],
    idx: usize,
}

impl PyRandom {
    /// `random.Random(seed)` for a non-negative integer seed: CPython's `init_by_array` on the seed's 32-bit words.
    pub fn seed(seed: u64) -> Self {
        const N: usize = 624;
        let mut key: Vec<u32> = Vec::new();
        let mut a = seed;
        loop {
            key.push(a as u32);
            a >>= 32;
            if a == 0 {
                break;
            }
        }
        let mut mt = [0u32; N];
        mt[0] = 19650218;
        for i in 1..N {
            mt[i] = 1812433253u32.wrapping_mul(mt[i - 1] ^ (mt[i - 1] >> 30)).wrapping_add(i as u32);
        }
        let (mut i, mut j) = (1usize, 0usize);
        for _ in 0..N.max(key.len()) {
            mt[i] = (mt[i] ^ (mt[i - 1] ^ (mt[i - 1] >> 30)).wrapping_mul(1664525))
                .wrapping_add(key[j]).wrapping_add(j as u32);
            i += 1;
            j += 1;
            if i >= N {
                mt[0] = mt[N - 1];
                i = 1;
            }
            if j >= key.len() {
                j = 0;
            }
        }
        for _ in 0..N - 1 {
            mt[i] = (mt[i] ^ (mt[i - 1] ^ (mt[i - 1] >> 30)).wrapping_mul(1566083941)).wrapping_sub(i as u32);
            i += 1;
            if i >= N {
                mt[0] = mt[N - 1];
                i = 1;
            }
        }
        mt[0] = 0x8000_0000;
        PyRandom { mt, idx: N }
    }

    /// `getrandbits(64)`: two words, the first the low one (CPython fills the long from its least significant word).
    pub fn getrandbits64(&mut self) -> u64 {
        let lo = self.gen() as u64;
        let hi = self.gen() as u64;
        lo | (hi << 32)
    }

    /// `randint(a, b)`.
    pub fn randint(&mut self, a: u64, b: u64) -> u64 {
        a + self.randbelow((b - a + 1) as usize) as u64
    }

    /// From `random.getstate()[1]`: 624 words and the index.
    pub fn from_state(mt: [u32; 624], idx: usize) -> Self {
        PyRandom { mt, idx }
    }

    fn gen(&mut self) -> u32 {
        const N: usize = 624;
        const M: usize = 397;
        const MAG: [u32; 2] = [0, 0x9908_b0df];
        if self.idx >= N {
            let mt = &mut self.mt;
            for kk in 0..N {
                let y = (mt[kk] & 0x8000_0000) | (mt[(kk + 1) % N] & 0x7fff_ffff);
                mt[kk] = mt[(kk + M) % N] ^ (y >> 1) ^ MAG[(y & 1) as usize];
            }
            self.idx = 0;
        }
        let mut y = self.mt[self.idx];
        self.idx += 1;
        y ^= y >> 11;
        y ^= (y << 7) & 0x9d2c_5680;
        y ^= (y << 15) & 0xefc6_0000;
        y ^= y >> 18;
        y
    }

    /// `random()`: a float in [0, 1) from 53 random bits.
    pub fn random(&mut self) -> f64 {
        let a = (self.gen() >> 5) as f64;
        let b = (self.gen() >> 6) as f64;
        (a * 67108864.0 + b) * (1.0 / 9007199254740992.0)
    }

    fn getrandbits(&mut self, k: u32) -> u32 {
        self.gen() >> (32 - k)
    }

    /// `_randbelow(n)`, which `randrange(n)` and `choice` use: rejection sampling on `n.bit_length()` bits.
    pub fn randbelow(&mut self, n: usize) -> usize {
        let n = n as u64;
        assert!(n > 0 && n < (1 << 32), "randbelow({})", n);
        let k = 64 - n.leading_zeros();
        let mut r = self.getrandbits(k) as u64;
        while r >= n {
            r = self.getrandbits(k) as u64;
        }
        r as usize
    }

    pub fn shuffle<T>(&mut self, v: &mut [T]) {
        for i in (1..v.len()).rev() {
            let j = self.randbelow(i + 1);
            v.swap(i, j);
        }
    }

    pub fn expovariate(&mut self, lambd: f64) -> f64 {
        -(1.0 - self.random()).ln() / lambd
    }

    /// `sample(population, k)`: a pool when the population is small next to k, else a set of chosen indices.
    pub fn sample<T: Copy>(&mut self, pop: &[T], k: usize) -> Vec<T> {
        let n = pop.len();
        assert!(k <= n, "sample larger than population");
        let mut setsize = 21usize;
        if k > 5 {
            let e = (((k * 3) as f64).ln() / 4f64.ln()).ceil() as u32;
            setsize += 4usize.pow(e);
        }
        let mut out = Vec::with_capacity(k);
        if n <= setsize {
            let mut pool = pop.to_vec();
            for i in 0..k {
                let j = self.randbelow(n - i);
                out.push(pool[j]);
                pool[j] = pool[n - i - 1];
            }
        } else {
            let mut selected = crate::hash::FSet::default();
            for _ in 0..k {
                let mut j = self.randbelow(n);
                while selected.contains(&j) {
                    j = self.randbelow(n);
                }
                selected.insert(j);
                out.push(pop[j]);
            }
        }
        out
    }
}

/// Python's `round()` of a float to an int: halves to even.
pub fn py_round(x: f64) -> usize {
    x.round_ties_even() as usize
}

/// Python's `sum()` of floats: left to right before 3.12, with Neumaier's compensation from 3.12 on.
pub struct PySum {
    pub compensated: bool,
}

impl PySum {
    pub fn sum(&self, xs: impl IntoIterator<Item = f64>) -> f64 {
        let mut f = 0.0f64;
        let mut c = 0.0f64;
        for x in xs {
            if self.compensated {
                let t = f + x;
                if f.abs() >= x.abs() {
                    c += (f - t) + x;
                } else {
                    c += (x - t) + f;
                }
                f = t;
            } else {
                f += x;
            }
        }
        if self.compensated && c != 0.0 && c.is_finite() {
            f += c;
        }
        f
    }

    /// `sum(xs) / max(1, len(xs))`, the model's mean of floats.
    pub fn mean(&self, xs: &[f64]) -> f64 {
        self.sum(xs.iter().cloned()) / (xs.len().max(1) as f64)
    }
}

/// The mean of counts, `sum(xs) / max(1, len(xs))`: an exact sum, then one division, as Python's int / int.
pub fn mean_count(xs: impl IntoIterator<Item = u64>) -> f64 {
    let (mut s, mut n) = (0u64, 0u64);
    for x in xs {
        s += x;
        n += 1;
    }
    s as f64 / n.max(1) as f64
}
