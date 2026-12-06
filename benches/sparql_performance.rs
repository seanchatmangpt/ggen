/// SPARQL Query Performance Benchmarks
/// Target: <50ms p95
use criterion::{black_box, criterion_group, criterion_main, Criterion, BenchmarkId};
use std::time::Duration;
use std::collections::HashMap;
use std::sync::Arc;

// Mock SPARQL engine for benchmarking
mod sparql_mock {
    use std::collections::HashMap;
    use std::sync::{Arc, Mutex};

    #[derive(Debug, Clone)]
    pub struct QueryResult {
        pub rows: Vec<HashMap<String, String>>,
        pub execution_time_ms: u64,
    }

    /// Baseline: No optimization
    pub struct BaselineEngine {
        data: Vec<HashMap<String, String>>,
    }

    impl BaselineEngine {
        pub fn new() -> Self {
            let mut data = Vec::new();
            for i in 0..1000 {
                let mut row = HashMap::new();
                row.insert("id".to_string(), i.to_string());
                row.insert("name".to_string(), format!("item_{}", i));
                row.insert("value".to_string(), (i * 100).to_string());
                data.push(row);
            }
            BaselineEngine { data }
        }

        pub fn query(&self, filter: &str) -> QueryResult {
            let start = std::time::Instant::now();

            let rows: Vec<_> = self
                .data
                .iter()
                .filter(|row| {
                    row.get("name")
                        .map(|n| n.contains(filter))
                        .unwrap_or(false)
                })
                .cloned()
                .collect();

            let execution_time_ms = start.elapsed().as_millis() as u64;
            QueryResult {
                rows,
                execution_time_ms,
            }
        }
    }

    /// Optimized: With query caching and indexes
    pub struct OptimizedEngine {
        data: Vec<HashMap<String, String>>,
        cache: Arc<Mutex<HashMap<String, QueryResult>>>,
        index: HashMap<String, Vec<usize>>,
    }

    impl OptimizedEngine {
        pub fn new() -> Self {
            let mut data = Vec::new();
            let mut index: HashMap<String, Vec<usize>> = HashMap::new();

            for i in 0..1000 {
                let mut row = HashMap::new();
                row.insert("id".to_string(), i.to_string());
                let name = format!("item_{}", i);
                row.insert("name".to_string(), name.clone());
                row.insert("value".to_string(), (i * 100).to_string());

                // Build index
                index.entry(name).or_default().push(i);

                data.push(row);
            }

            OptimizedEngine {
                data,
                cache: Arc::new(Mutex::new(HashMap::new())),
                index,
            }
        }

        pub fn query(&self, filter: &str) -> QueryResult {
            // Check cache first
            {
                let cache = self.cache.lock().unwrap();
                if let Some(cached) = cache.get(filter) {
                    return cached.clone();
                }
            }

            let start = std::time::Instant::now();

            // Use index if possible
            let rows: Vec<_> = if let Some(indices) = self.index.get(filter) {
                indices.iter().map(|&i| self.data[i].clone()).collect()
            } else {
                self.data
                    .iter()
                    .filter(|row| {
                        row.get("name")
                            .map(|n| n.contains(filter))
                            .unwrap_or(false)
                    })
                    .cloned()
                    .collect()
            };

            let execution_time_ms = start.elapsed().as_millis() as u64;
            let result = QueryResult {
                rows,
                execution_time_ms,
            };

            // Cache result
            {
                let mut cache = self.cache.lock().unwrap();
                if cache.len() < 100 {
                    cache.insert(filter.to_string(), result.clone());
                }
            }

            result
        }

        pub fn clear_cache(&self) {
            self.cache.lock().unwrap().clear();
        }
    }
}

use sparql_mock::*;

fn benchmark_sparql_baseline(c: &mut Criterion) {
    let mut group = c.benchmark_group("sparql_baseline");
    group.measurement_time(Duration::from_secs(10));
    group.sample_size(500);

    let engine = BaselineEngine::new();
    let queries = vec!["item_100", "item_500", "item_999"];

    for query in queries {
        group.bench_with_input(
            BenchmarkId::from_parameter(query),
            &query,
            |b, &query| {
                b.iter(|| {
                    let result = engine.query(black_box(query));
                    black_box(result);
                });
            },
        );
    }

    group.finish();
}

fn benchmark_sparql_optimized(c: &mut Criterion) {
    let mut group = c.benchmark_group("sparql_optimized");
    group.measurement_time(Duration::from_secs(10));
    group.sample_size(500);

    let engine = OptimizedEngine::new();
    let queries = vec!["item_100", "item_500", "item_999"];

    for query in queries {
        group.bench_with_input(
            BenchmarkId::from_parameter(query),
            &query,
            |b, &query| {
                b.iter(|| {
                    let result = engine.query(black_box(query));
                    black_box(result);
                });
            },
        );
    }

    group.finish();
}

fn benchmark_query_cache(c: &mut Criterion) {
    let mut group = c.benchmark_group("query_cache");

    let engine = OptimizedEngine::new();

    group.bench_function("first_query_cold", |b| {
        b.iter(|| {
            engine.clear_cache();
            let result = engine.query(black_box("item_500"));
            black_box(result);
        });
    });

    group.bench_function("repeated_query_hot", |b| {
        engine.query("item_500"); // Prime cache
        b.iter(|| {
            let result = engine.query(black_box("item_500"));
            black_box(result);
        });
    });

    group.finish();
}

fn benchmark_query_complexity(c: &mut Criterion) {
    let mut group = c.benchmark_group("query_complexity");

    let baseline = BaselineEngine::new();
    let optimized = OptimizedEngine::new();

    for result_count in [1, 10, 100].iter() {
        let query = format!("item_{}", 1000 - result_count);

        group.bench_with_input(
            BenchmarkId::new("baseline", result_count),
            &query,
            |b, query| {
                b.iter(|| baseline.query(black_box(query)));
            },
        );

        group.bench_with_input(
            BenchmarkId::new("optimized", result_count),
            &query,
            |b, query| {
                b.iter(|| optimized.query(black_box(query)));
            },
        );
    }

    group.finish();
}

criterion_group!(
    sparql_benches,
    benchmark_sparql_baseline,
    benchmark_sparql_optimized,
    benchmark_query_cache,
    benchmark_query_complexity
);

criterion_main!(sparql_benches);
