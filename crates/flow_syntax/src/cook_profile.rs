//! Exclusive cook phase samples on the owning thread, with opt-in allocation counters.
use std::{cell::RefCell, marker::PhantomData, rc::Rc, time::Instant};

#[derive(Clone, Copy, Debug)]
pub enum Phase {
    Evaluation,
    Planning,
    Binding,
    CachedBinding,
    CaptureRewrite,
    FallbackBinding,
    Encoding,
    Submission,
    DeviceWait,
    Extent,
    Publish,
    Retire,
    Other,
}

pub const PHASES: [Phase; 13] = [
    Phase::Evaluation, Phase::Planning, Phase::Binding, Phase::CachedBinding, Phase::CaptureRewrite,
    Phase::FallbackBinding, Phase::Encoding,
    Phase::Submission, Phase::DeviceWait, Phase::Extent, Phase::Publish, Phase::Retire, Phase::Other,
];

#[derive(Clone, Copy, Debug, Default)]
pub struct Totals {
    pub nanos: u64,
    pub allocations: u64,
    pub entries: u64,
}

struct Sample {
    counter: fn() -> u64,
    phase: Phase,
    started: Instant,
    allocations: u64,
    totals: [Totals; PHASES.len()],
}

thread_local! {
    static SAMPLE: RefCell<Option<Sample>> = const { RefCell::new(None) };
}

impl Sample {
    fn account(&mut self) {
        let now = Instant::now();
        let allocations = (self.counter)();
        let out = &mut self.totals[self.phase as usize];
        out.nanos += (now - self.started).as_nanos() as u64;
        out.allocations += allocations.saturating_sub(self.allocations);
        self.started = now;
        self.allocations = allocations;
    }

    fn enter(&mut self, phase: Phase) -> Phase {
        self.account();
        self.totals[phase as usize].entries += 1;
        std::mem::replace(&mut self.phase, phase)
    }
}

pub struct Capture(PhantomData<Rc<()>>);
impl Capture {
    pub fn start(counter: fn() -> u64) -> Self {
        SAMPLE.with(|cell| {
            let mut slot = cell.borrow_mut();
            assert!(slot.is_none(), "cook captures cannot nest");
            *slot = Some(Sample {
                counter, phase: Phase::Other, started: Instant::now(),
                allocations: counter(), totals: [Totals::default(); PHASES.len()],
            });
        });
        Self(PhantomData)
    }

    pub fn finish(self) -> [Totals; PHASES.len()] {
        SAMPLE.with(|cell| {
            let mut sample = cell.borrow_mut().take().expect("active cook capture");
            sample.account();
            sample.totals
        })
    }
}

impl Drop for Capture {
    fn drop(&mut self) {
        SAMPLE.with(|cell| { cell.borrow_mut().take(); });
    }
}

pub struct Scope(Option<Phase>, PhantomData<Rc<()>>);

pub fn enter(phase: Phase) -> Scope {
    Scope(SAMPLE.with(|cell| cell.borrow_mut().as_mut().map(|sample| sample.enter(phase))), PhantomData)
}

impl Drop for Scope {
    fn drop(&mut self) {
        if let Some(parent) = self.0 {
            SAMPLE.with(|cell| {
                if let Some(sample) = cell.borrow_mut().as_mut() {
                    sample.account();
                    sample.phase = parent;
                }
            });
        }
    }
}
