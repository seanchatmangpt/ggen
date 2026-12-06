/// Performance metrics and monitoring

use napi::bindgen_prelude::*;
use napi_derive::napi;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::time::Instant;

/// Performance metrics for monitoring FFI overhead
#[napi]
pub struct PerformanceMetrics {
    total_calls: Arc<AtomicUsize>,
    total_duration_micros: Arc<AtomicU64>,
    template_renders: Arc<AtomicUsize>,
    sparql_queries: Arc<AtomicUsize>,
    ai_requests: Arc<AtomicUsize>,
}

#[napi]
impl PerformanceMetrics {
    /// Create a new metrics collector
    #[napi(constructor)]
    pub fn new() -> Self {
        Self {
            total_calls: Arc::new(AtomicUsize::new(0)),
            total_duration_micros: Arc::new(AtomicU64::new(0)),
            template_renders: Arc::new(AtomicUsize::new(0)),
            sparql_queries: Arc::new(AtomicUsize::new(0)),
            ai_requests: Arc::new(AtomicUsize::new(0)),
        }
    }

    /// Record a function call with duration
    pub fn record_call(&self, duration_micros: u64, call_type: &str) {
        self.total_calls.fetch_add(1, Ordering::Relaxed);
        self.total_duration_micros.fetch_add(duration_micros, Ordering::Relaxed);

        match call_type {
            "template" => { self.template_renders.fetch_add(1, Ordering::Relaxed); }
            "sparql" => { self.sparql_queries.fetch_add(1, Ordering::Relaxed); }
            "ai" => { self.ai_requests.fetch_add(1, Ordering::Relaxed); }
            _ => {}
        }
    }

    /// Get total number of FFI calls
    #[napi]
    pub fn get_total_calls(&self) -> u32 {
        self.total_calls.load(Ordering::Relaxed) as u32
    }

    /// Get average FFI call duration in milliseconds
    #[napi]
    pub fn get_avg_duration_ms(&self) -> f64 {
        let total_calls = self.total_calls.load(Ordering::Relaxed) as u64;
        if total_calls == 0 {
            return 0.0;
        }

        let total_micros = self.total_duration_micros.load(Ordering::Relaxed);
        (total_micros as f64 / total_calls as f64) / 1000.0
    }

    /// Get total template renders
    #[napi]
    pub fn get_template_renders(&self) -> u32 {
        self.template_renders.load(Ordering::Relaxed) as u32
    }

    /// Get total SPARQL queries
    #[napi]
    pub fn get_sparql_queries(&self) -> u32 {
        self.sparql_queries.load(Ordering::Relaxed) as u32
    }

    /// Get total AI requests
    #[napi]
    pub fn get_ai_requests(&self) -> u32 {
        self.ai_requests.load(Ordering::Relaxed) as u32
    }

    /// Reset all metrics
    #[napi]
    pub fn reset(&self) {
        self.total_calls.store(0, Ordering::Relaxed);
        self.total_duration_micros.store(0, Ordering::Relaxed);
        self.template_renders.store(0, Ordering::Relaxed);
        self.sparql_queries.store(0, Ordering::Relaxed);
        self.ai_requests.store(0, Ordering::Relaxed);
    }

    /// Get metrics summary as JSON
    #[napi]
    pub fn get_summary(&self) -> String {
        serde_json::json!({
            "total_calls": self.get_total_calls(),
            "avg_duration_ms": self.get_avg_duration_ms(),
            "template_renders": self.get_template_renders(),
            "sparql_queries": self.get_sparql_queries(),
            "ai_requests": self.get_ai_requests(),
        }).to_string()
    }
}

/// Timer for measuring FFI call duration
pub struct CallTimer {
    start: Instant,
    metrics: Arc<PerformanceMetrics>,
    call_type: String,
}

impl CallTimer {
    pub fn new(metrics: Arc<PerformanceMetrics>, call_type: &str) -> Self {
        Self {
            start: Instant::now(),
            metrics,
            call_type: call_type.to_string(),
        }
    }
}

impl Drop for CallTimer {
    fn drop(&mut self) {
        let duration_micros = self.start.elapsed().as_micros() as u64;
        self.metrics.record_call(duration_micros, &self.call_type);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::thread;
    use std::time::Duration;

    #[test]
    fn test_metrics_recording() {
        let metrics = PerformanceMetrics::new();

        metrics.record_call(1000, "template");
        metrics.record_call(2000, "sparql");

        assert_eq!(metrics.get_total_calls(), 2);
        assert_eq!(metrics.get_template_renders(), 1);
        assert_eq!(metrics.get_sparql_queries(), 1);
        assert!(metrics.get_avg_duration_ms() > 0.0);
    }

    #[test]
    fn test_metrics_reset() {
        let metrics = PerformanceMetrics::new();

        metrics.record_call(1000, "template");
        metrics.reset();

        assert_eq!(metrics.get_total_calls(), 0);
        assert_eq!(metrics.get_avg_duration_ms(), 0.0);
    }

    #[test]
    fn test_call_timer() {
        let metrics = Arc::new(PerformanceMetrics::new());

        {
            let _timer = CallTimer::new(Arc::clone(&metrics), "template");
            thread::sleep(Duration::from_millis(10));
        }

        assert_eq!(metrics.get_total_calls(), 1);
        assert!(metrics.get_avg_duration_ms() >= 10.0);
    }
}
