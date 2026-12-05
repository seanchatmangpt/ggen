//! Court: hostile external text must not panic or blow up in graph helpers.

use ggen_engine::graph::{glob_matches, DeterministicGraph};
use std::time::{Duration, Instant};

/// Old recursive implementation, kept as the differential oracle.
fn oracle(pattern: &str, path: &str) -> bool {
    fn go(p: &[u8], t: &[u8]) -> bool {
        match p.first() {
            None => t.is_empty(),
            Some(b'*') => {
                let rest = &p[1..];
                if rest.first() == Some(&b'*') {
                    let rest2 = &rest[1..];
                    go(rest2, t) || (!t.is_empty() && go(p, &t[1..]))
                } else {
                    go(rest, t) || (!t.is_empty() && t[0] != b'/' && go(p, &t[1..]))
                }
            }
            Some(b'?') => !t.is_empty() && t[0] != b'/' && go(&p[1..], &t[1..]),
            Some(&c) => !t.is_empty() && t[0] == c && go(&p[1..], &t[1..]),
        }
    }
    go(pattern.as_bytes(), path.as_bytes())
}

struct Lcg(u64);
impl Lcg {
    fn next(&mut self) -> u64 {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        self.0 >> 33
    }
    fn string(&mut self, alphabet: &[u8], max_len: u64) -> String {
        let len = self.next() % (max_len + 1);
        (0..len)
            .map(|_| {
                let idx = usize::try_from(self.next() % alphabet.len() as u64).unwrap_or(0);
                alphabet[idx] as char
            })
            .collect()
    }
}

#[test]
fn glob_matches_agrees_with_recursive_oracle() {
    let mut rng = Lcg(0x5EED_1234);
    for _ in 0..20_000 {
        let pat = rng.string(b"ab/*?", 7);
        let text = rng.string(b"ab/", 8);
        assert_eq!(
            glob_matches(&pat, &text),
            oracle(&pat, &text),
            "pattern={pat:?} text={text:?}"
        );
    }
}

#[test]
fn glob_pathological_pattern_completes() {
    let text = "a".repeat(10_000);
    let start = Instant::now();
    let got = glob_matches("*a*a*a*a*a*a*b", &text);
    let elapsed = start.elapsed();
    assert!(!got);
    assert!(
        elapsed < Duration::from_secs(5),
        "pathological glob took {elapsed:?}"
    );
}

#[test]
fn sparql_update_sniff_survives_non_char_boundary_prefixes() {
    let g = match DeterministicGraph::new() {
        Ok(g) => g,
        Err(e) => panic!("graph construction failed: {e}"),
    };
    for q in ["AD€", "  AD€", "WIT€", "INSER€", "€", "DELET€ x", "é"] {
        // Truncated keywords are not UPDATE sniffs: generic typed parse refusal.
        let msg = match g.query(q) {
            Ok(_) => panic!("{q:?} should be refused, not accepted"),
            Err(e) => e.to_string(),
        };
        assert!(
            msg.contains("[FM-GRAPH-003]") && msg.contains("SPARQL parse failed"),
            "{q:?} wrong refusal: {msg}"
        );
    }
}

#[test]
fn bind_rebind_scan_is_not_quadratic_and_handles_multibyte() {
    let g = match DeterministicGraph::new() {
        Ok(g) => g,
        Err(e) => panic!("graph construction failed: {e}"),
    };
    let q = format!("SELECT * WHERE {{ {} é BIND( }}", "bind ".repeat(20_000));
    let start = Instant::now();
    let msg = match g.query(&q) {
        Ok(_) => panic!("hostile bind query accepted"),
        Err(e) => e.to_string(),
    };
    let elapsed = start.elapsed();
    assert!(msg.contains("[FM-GRAPH-"), "untyped refusal: {msg}");
    assert!(
        elapsed < Duration::from_secs(10),
        "bind scan took {elapsed:?}"
    );
}

/// Min-of-3 wall time of a refused query.
fn refusal_time(g: &DeterministicGraph, q: &str) -> Duration {
    (0..3)
        .map(|_| {
            let t = Instant::now();
            assert!(g.query(q).is_err());
            t.elapsed()
        })
        .min()
        .unwrap_or_default()
}

#[test]
fn bind_with_open_paren_scan_is_linear_by_ratio_fence() {
    let g = match DeterministicGraph::new() {
        Ok(g) => g,
        Err(e) => panic!("graph construction failed: {e}"),
    };
    // Each `bind (` opens a paren that never closes: the pre-fix scan ran to
    // end-of-string per bind (quadratic). Baseline: same size, no `(`.
    let hostile = format!("SELECT * WHERE {{ {} }}", "bind (".repeat(20_000));
    let baseline = format!("SELECT * WHERE {{ {} }}", "bind x".repeat(20_000));
    assert_eq!(hostile.len(), baseline.len());
    let base = refusal_time(&g, &baseline);
    let hot = refusal_time(&g, &hostile);
    assert!(
        hot <= base * 3 + Duration::from_millis(50),
        "quadratic bind scan: hostile {hot:?} vs baseline {base:?}"
    );
}
