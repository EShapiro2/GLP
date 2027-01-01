//! The social graph, fixed for the run: compressed adjacency (one offsets array, one targets array), 4 bytes per
//! directed edge.  Agents are 0..n.

use crate::rng::Rng;

/// Who is whose friend, as the contracts' acts read it: the fixed `Graph`, or the growing one of a scenario
/// (scenarios.rs's `Social`, where a person may come back with a new phone).  Each list sorted.
pub trait Friends {
    fn of(&self, u: u32) -> &[u32];
    fn has(&self, u: u32, v: u32) -> bool {
        self.of(u).binary_search(&v).is_ok()
    }
}

impl Friends for Graph {
    fn of(&self, u: u32) -> &[u32] {
        Graph::of(self, u)
    }
}

pub struct Graph {
    off: Vec<u32>,
    adj: Vec<u32>,
}

impl Graph {
    /// From undirected edges; loops and repeated edges dropped; each neighbour list sorted.
    pub fn from_edges(n: usize, edges: &mut Vec<(u32, u32)>) -> Graph {
        for e in edges.iter_mut() {
            if e.0 > e.1 {
                *e = (e.1, e.0);
            }
        }
        edges.retain(|e| e.0 != e.1);
        edges.sort_unstable();
        edges.dedup();
        assert!(edges.len() * 2 < u32::MAX as usize, "too many edges for u32 offsets");
        let mut deg = vec![0u32; n + 1];
        for &(u, v) in edges.iter() {
            assert!((v as usize) < n, "edge to agent {} of {}", v, n);
            deg[u as usize] += 1;
            deg[v as usize] += 1;
        }
        let mut off = vec![0u32; n + 1];
        for i in 0..n {
            off[i + 1] = off[i] + deg[i];
        }
        let mut fill = off.clone();
        let mut adj = vec![0u32; off[n] as usize];
        for &(u, v) in edges.iter() {
            adj[fill[u as usize] as usize] = v;
            fill[u as usize] += 1;
            adj[fill[v as usize] as usize] = u;
            fill[v as usize] += 1;
        }
        for i in 0..n {
            adj[off[i] as usize..off[i + 1] as usize].sort_unstable();
        }
        Graph { off, adj }
    }

    /// Watts–Strogatz: a ring where each agent knows its k/2 next on each side, each edge rewired with probability
    /// beta to a random agent.  A rewiring onto an existing edge is dropped, so the mean degree is a little under k.
    pub fn watts_strogatz(n: usize, k: usize, beta: f64, rng: &mut Rng) -> Graph {
        let mut edges = Vec::with_capacity(n * k / 2);
        for u in 0..n {
            for j in 1..=k / 2 {
                let v = (u + j) % n;
                let v = if rng.chance(beta) { rng.below(n) } else { v };
                edges.push((u as u32, v as u32));
            }
        }
        Graph::from_edges(n, &mut edges)
    }

    /// Read "u v" lines (a graph written by another tool, e.g. Python's or an sGLP run's).  Agents numbered from 0.
    pub fn read_edges(path: &str, n: usize) -> Graph {
        let text = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {}", path, e));
        let mut edges = Vec::new();
        for line in text.lines() {
            let mut it = line.split_whitespace().map(|w| w.parse::<u32>().expect("an agent number"));
            if let (Some(u), Some(v)) = (it.next(), it.next()) {
                edges.push((u, v));
            }
        }
        Graph::from_edges(n, &mut edges)
    }

    pub fn n(&self) -> usize {
        self.off.len() - 1
    }

    pub fn edges(&self) -> usize {
        self.adj.len() / 2
    }

    pub fn of(&self, u: u32) -> &[u32] {
        &self.adj[self.off[u as usize] as usize..self.off[u as usize + 1] as usize]
    }

    pub fn has(&self, u: u32, v: u32) -> bool {
        self.of(u).binary_search(&v).is_ok()
    }

    pub fn bytes(&self) -> usize {
        (self.off.capacity() + self.adj.capacity()) * 4
    }
}
