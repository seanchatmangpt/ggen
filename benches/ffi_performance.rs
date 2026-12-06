/// FFI Performance Benchmarks
/// Target: <1ms per FFI call
use criterion::{black_box, criterion_group, criterion_main, Criterion, BenchmarkId};
use std::time::Duration;

// Mock FFI bindings for benchmarking
mod ffi_mock {
    use serde::{Deserialize, Serialize};

    #[derive(Debug, Clone, Serialize, Deserialize)]
    pub struct TemplateInput {
        pub name: String,
        pub data: Vec<u8>,
        pub metadata: std::collections::HashMap<String, String>,
    }

    #[derive(Debug, Clone, Serialize, Deserialize)]
    pub struct TemplateOutput {
        pub result: String,
        pub metrics: Vec<u64>,
    }

    /// Baseline: Standard serialization (current approach)
    pub fn ffi_call_baseline(input: &TemplateInput) -> TemplateOutput {
        let json = serde_json::to_string(input).unwrap();
        let output_json = format!(r#"{{"result": "processed_{}", "metrics": [1, 2, 3]}}"#, json.len());
        serde_json::from_str(&output_json).unwrap()
    }

    /// Optimized: Zero-copy with manual serialization
    pub fn ffi_call_optimized(input: &TemplateInput) -> TemplateOutput {
        // Simulate zero-copy transfer using buffer
        let name_len = input.name.len();
        let data_len = input.data.len();
        let metadata_len = input.metadata.len();

        TemplateOutput {
            result: format!("processed_{}_{}_{}", name_len, data_len, metadata_len),
            metrics: vec![name_len as u64, data_len as u64, metadata_len as u64],
        }
    }

    /// Object pool for reducing allocations
    pub struct ObjectPool<T> {
        pool: Vec<T>,
        factory: fn() -> T,
    }

    impl<T> ObjectPool<T> {
        pub fn new(size: usize, factory: fn() -> T) -> Self {
            let pool = (0..size).map(|_| factory()).collect();
            ObjectPool { pool, factory }
        }

        pub fn acquire(&mut self) -> T {
            self.pool.pop().unwrap_or_else(|| (self.factory)())
        }

        pub fn release(&mut self, obj: T) {
            if self.pool.len() < 100 {
                self.pool.push(obj);
            }
        }
    }
}

use ffi_mock::*;

fn benchmark_ffi_baseline(c: &mut Criterion) {
    let mut group = c.benchmark_group("ffi_baseline");
    group.measurement_time(Duration::from_secs(10));
    group.sample_size(1000);

    let input = TemplateInput {
        name: "test_template".to_string(),
        data: vec![0u8; 1024],
        metadata: [
            ("key1".to_string(), "value1".to_string()),
            ("key2".to_string(), "value2".to_string()),
        ]
        .iter()
        .cloned()
        .collect(),
    };

    group.bench_function("standard_serialization", |b| {
        b.iter(|| {
            let output = ffi_call_baseline(black_box(&input));
            black_box(output);
        });
    });

    group.finish();
}

fn benchmark_ffi_optimized(c: &mut Criterion) {
    let mut group = c.benchmark_group("ffi_optimized");
    group.measurement_time(Duration::from_secs(10));
    group.sample_size(1000);

    let input = TemplateInput {
        name: "test_template".to_string(),
        data: vec![0u8; 1024],
        metadata: [
            ("key1".to_string(), "value1".to_string()),
            ("key2".to_string(), "value2".to_string()),
        ]
        .iter()
        .cloned()
        .collect(),
    };

    group.bench_function("zero_copy_transfer", |b| {
        b.iter(|| {
            let output = ffi_call_optimized(black_box(&input));
            black_box(output);
        });
    });

    group.finish();
}

fn benchmark_object_pool(c: &mut Criterion) {
    let mut group = c.benchmark_group("object_pool");
    group.measurement_time(Duration::from_secs(10));

    let factory = || TemplateInput {
        name: String::new(),
        data: Vec::new(),
        metadata: std::collections::HashMap::new(),
    };

    group.bench_function("with_pool", |b| {
        let mut pool = ObjectPool::new(10, factory);
        b.iter(|| {
            let mut obj = pool.acquire();
            obj.name = "test".to_string();
            obj.data = vec![1, 2, 3];
            pool.release(obj);
        });
    });

    group.bench_function("without_pool", |b| {
        b.iter(|| {
            let mut obj = factory();
            obj.name = "test".to_string();
            obj.data = vec![1, 2, 3];
            black_box(obj);
        });
    });

    group.finish();
}

fn benchmark_ffi_data_sizes(c: &mut Criterion) {
    let mut group = c.benchmark_group("ffi_data_sizes");

    for size in [64, 256, 1024, 4096, 16384].iter() {
        let input = TemplateInput {
            name: "test_template".to_string(),
            data: vec![0u8; *size],
            metadata: Default::default(),
        };

        group.bench_with_input(BenchmarkId::new("baseline", size), &input, |b, input| {
            b.iter(|| ffi_call_baseline(black_box(input)));
        });

        group.bench_with_input(BenchmarkId::new("optimized", size), &input, |b, input| {
            b.iter(|| ffi_call_optimized(black_box(input)));
        });
    }

    group.finish();
}

criterion_group!(
    ffi_benches,
    benchmark_ffi_baseline,
    benchmark_ffi_optimized,
    benchmark_object_pool,
    benchmark_ffi_data_sizes
);

criterion_main!(ffi_benches);
