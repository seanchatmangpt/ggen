//! Shared bounded-poll helpers for the ggen-mcp e2e tests (ROW V2611-4247).
//!
//! Included via `#[path = "common_wait.rs"] mod common_wait;`. Time is never a
//! proxy for state here: callers poll a real observable against a deadline.
//! The single sleep in this file is the audited poll step.
#![allow(dead_code)]

use std::sync::mpsc::Receiver;
use std::time::{Duration, Instant};

use serde_json::Value;

/// Overall budget for every observable in these tests.
pub const WAIT_DEADLINE: Duration = Duration::from_secs(10);

const POLL_INTERVAL: Duration = Duration::from_millis(20);

/// Poll `observe` until it returns true or `deadline` elapses.
/// Returns whether the observable was seen within the budget.
pub fn wait_until(deadline: Duration, mut observe: impl FnMut() -> bool) -> bool {
    let end = Instant::now() + deadline;
    loop {
        if observe() {
            return true;
        }
        if Instant::now() >= end {
            return false;
        }
        // SLEEP-CLASS: POLL-STEP
        std::thread::sleep(POLL_INTERVAL);
    }
}

/// Retry touch-and-observe: `touch(attempt)` runs immediately and again every
/// `retouch_every` (must exceed the watcher's debounce window, or constant
/// touching would starve the debouncer), while `observe` is polled until it
/// yields `Some` or `deadline` elapses. This covers OS watch-registration
/// races without guessing a grace period.
pub fn touch_until<T>(
    deadline: Duration, retouch_every: Duration, mut touch: impl FnMut(u32),
    mut observe: impl FnMut() -> Option<T>,
) -> Option<T> {
    let mut attempt = 0u32;
    let mut last_touch: Option<Instant> = None;
    let mut out: Option<T> = None;
    wait_until(deadline, || {
        if last_touch.map_or(true, |t| t.elapsed() >= retouch_every) {
            touch(attempt);
            attempt += 1;
            last_touch = Some(Instant::now());
        }
        out = observe();
        out.is_some()
    });
    out
}

/// Non-blocking drain of `rx`: return the first frame satisfying `pred`,
/// discarding non-matching frames, or `None` if the channel is currently empty.
pub fn try_frame_matching(rx: &Receiver<Value>, pred: impl Fn(&Value) -> bool) -> Option<Value> {
    while let Ok(frame) = rx.try_recv() {
        if pred(&frame) {
            return Some(frame);
        }
    }
    None
}
