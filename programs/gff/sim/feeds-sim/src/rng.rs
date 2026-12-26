//! A small, fast, seeded generator: xoshiro256**, seeded through SplitMix64.  The same seed gives the same run on
//! any machine.  Give each part of the model its own stream (`Rng::stream`), so that adding a draw in one part
//! (the persons, a scenario, a measure) does not change what another part draws.

pub struct Rng {
    s: [u64; 4],
}

fn splitmix(z: &mut u64) -> u64 {
    *z = z.wrapping_add(0x9e37_79b9_7f4a_7c15);
    let mut x = *z;
    x = (x ^ (x >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    x ^ (x >> 31)
}

impl Rng {
    pub fn new(seed: u64) -> Self {
        let mut z = seed;
        Rng { s: [splitmix(&mut z), splitmix(&mut z), splitmix(&mut z), splitmix(&mut z)] }
    }

    /// Stream `id` of a run's seed: independent of the run's other streams.
    pub fn stream(seed: u64, id: u64) -> Self {
        let mut z = seed ^ id.wrapping_mul(0xd605_bbb5_8c8a_bbb7);
        Rng::new(splitmix(&mut z))
    }

    pub fn next_u64(&mut self) -> u64 {
        let s = &mut self.s;
        let result = s[1].wrapping_mul(5).rotate_left(7).wrapping_mul(9);
        let t = s[1] << 17;
        s[2] ^= s[0];
        s[3] ^= s[1];
        s[1] ^= s[2];
        s[0] ^= s[3];
        s[2] ^= t;
        s[3] = s[3].rotate_left(45);
        result
    }

    /// A float in [0, 1) from 53 random bits.
    pub fn float(&mut self) -> f64 {
        (self.next_u64() >> 11) as f64 * (1.0 / 9007199254740992.0)
    }

    /// Uniform in 0..n, unbiased (Lemire's method).  n > 0.
    pub fn below(&mut self, n: usize) -> usize {
        assert!(n > 0, "below(0)");
        let n = n as u64;
        let mut m = (self.next_u64() as u128) * (n as u128);
        if (m as u64) < n {
            let t = n.wrapping_neg() % n;
            while (m as u64) < t {
                m = (self.next_u64() as u128) * (n as u128);
            }
        }
        (m >> 64) as usize
    }

    /// True with probability p.
    pub fn chance(&mut self, p: f64) -> bool {
        self.float() < p
    }

    /// An exponential delay with the given rate (mean 1 / rate).
    pub fn expo(&mut self, rate: f64) -> f64 {
        -(1.0 - self.float()).ln() / rate
    }

    pub fn choose<'a, T>(&mut self, xs: &'a [T]) -> Option<&'a T> {
        if xs.is_empty() {
            None
        } else {
            Some(&xs[self.below(xs.len())])
        }
    }

    pub fn shuffle<T>(&mut self, xs: &mut [T]) {
        for i in (1..xs.len()).rev() {
            let j = self.below(i + 1);
            xs.swap(i, j);
        }
    }

    /// k distinct indices of 0..n, in random order.  Floyd's algorithm when k is small next to n (memory k),
    /// else a partial shuffle (memory n).
    pub fn sample(&mut self, n: usize, k: usize) -> Vec<usize> {
        assert!(k <= n, "sample of {} from {}", k, n);
        if k * 4 >= n {
            let mut all: Vec<usize> = (0..n).collect();
            for i in 0..k {
                let j = i + self.below(n - i);
                all.swap(i, j);
            }
            all.truncate(k);
            return all;
        }
        let mut chosen = crate::hash::FSet::default();
        let mut out = Vec::with_capacity(k);
        for j in n - k..n {
            let t = self.below(j + 1);
            let x = if chosen.contains(&t) { j } else { t };
            chosen.insert(x);
            out.push(x);
        }
        self.shuffle(&mut out);
        out
    }
}

#[cfg(test)]
mod tests {
    use super::Rng;

    #[test]
    fn same_seed_same_draws_and_streams_differ() {
        let (mut a, mut b, mut c) = (Rng::new(7), Rng::new(7), Rng::stream(7, 1));
        let xs: Vec<u64> = (0..100).map(|_| a.next_u64()).collect();
        assert_eq!(xs, (0..100).map(|_| b.next_u64()).collect::<Vec<_>>());
        assert_ne!(xs, (0..100).map(|_| c.next_u64()).collect::<Vec<_>>());
    }

    #[test]
    fn below_is_in_range_and_uniform_enough() {
        let mut r = Rng::new(1);
        let mut counts = [0u32; 6];
        for _ in 0..60000 {
            counts[r.below(6)] += 1;
        }
        assert!(counts.iter().all(|&c| (9000..11000).contains(&c)), "{:?}", counts);
    }

    #[test]
    fn sample_is_distinct_in_both_branches() {
        let mut r = Rng::new(3);
        for &(n, k) in &[(10, 10), (10, 3), (100000, 50)] {
            let mut s = r.sample(n, k);
            assert_eq!(s.len(), k);
            assert!(s.iter().all(|&x| x < n));
            s.sort_unstable();
            s.dedup();
            assert_eq!(s.len(), k);
        }
    }
}
