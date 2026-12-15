//! Device-timed admission for synchronous offline trace and resolve work.
use std::{ops::Range, time::Duration};

const ALIGNMENT: i64 = 64;
const INITIAL_PIXELS: i64 = 256;
const MAX_PIXELS: i64 = 1 << 20;
const HARD_LIMIT: Duration = Duration::from_millis(1500);

#[derive(Debug)]
pub struct Budget {
    target: Duration,
    next_pixels: i64,
    pub max_observed: Duration,
    pub submissions: u64,
}

impl Budget {
    pub fn new(target: Duration) -> Self {
        Self {
            target, next_pixels: INITIAL_PIXELS, max_observed: Duration::ZERO, submissions: 0,
        }
    }

    pub fn run(
        &mut self, pixels: i64, mut submit: impl FnMut(Range<i64>) -> Result<Duration, String>,
    ) -> Result<(), String> {
        let mut start = 0;
        while start < pixels {
            let count = self.next_pixels.min(pixels - start);
            let elapsed = submit(start..start + count)?;
            self.submissions += 1;
            self.max_observed = self.max_observed.max(elapsed);
            if elapsed >= HARD_LIMIT || (elapsed > self.target && count <= ALIGNMENT) {
                return Err(format!("Offline GPU work took {:.1} ms for {count} pixels.",
                    elapsed.as_secs_f64() * 1000.));
            }
            if elapsed != Duration::ZERO && count == self.next_pixels {
                // Spend half the target, allowing sudden changes in ray cost between adjacent blocks.
                let estimate = count as f64 * self.target.as_secs_f64() / (2. * elapsed.as_secs_f64());
                let aligned = (estimate as i64 / ALIGNMENT) * ALIGNMENT;
                self.next_pixels = aligned.clamp(ALIGNMENT, MAX_PIXELS.min(count * 2));
            }
            start += count;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn offline_budget_admits_slow_device_work() {
        let target = Duration::from_millis(60);
        let mut budget = Budget::new(target);
        for speed in [80, 80, 160, 160, 40] {
            let mut end = 0;
            budget.run(12039, |range| {
                assert_eq!(range.start, end);
                assert_eq!(range.start % ALIGNMENT, 0);
                end = range.end;
                let measured = Duration::from_micros((range.end - range.start) as u64 * speed);
                assert!(measured <= target, "{range:?} took {measured:?}");
                Ok(measured)
            }).unwrap();
            assert_eq!(end, 12039);
        }
        assert!(budget.max_observed > Duration::from_millis(15));
        assert!(budget.submissions > 10);
    }

    #[test]
    fn offline_budget_does_not_repeat_an_overlong_submission() {
        let mut budget = Budget::new(Duration::from_millis(60));
        let result = budget.run(10_000, |_| Ok(Duration::from_millis(1750)));
        assert!(result.is_err());
        assert_eq!(budget.submissions, 1);
    }
}
