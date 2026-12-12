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
    OutputBuffers,
    DispatchSetup,
    KernelInputs,
    Placeholders,
    Encoding,
    Submission,
    DeviceWait,
    Extent,
    Publish,
    Retire,
    Other,
}

pub const PHASES: [Phase; 17] = [
    Phase::Evaluation, Phase::Planning, Phase::Binding, Phase::CachedBinding, Phase::CaptureRewrite,
    Phase::FallbackBinding, Phase::OutputBuffers, Phase::DispatchSetup, Phase::KernelInputs, Phase::Placeholders, Phase::Encoding,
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
    sites: Option<Vec<SiteTotals>>,
    site: Option<usize>,
}

pub struct SiteTotals {
    pub name: String,
    pub phases: [Totals; PHASES.len()],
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
        let count = allocations.saturating_sub(self.allocations);
        out.allocations += count;
        if let (Some(sites), Some(index)) = (&mut self.sites, self.site) {
            let phase = &mut sites[index].phases[self.phase as usize];
            phase.nanos += (now - self.started).as_nanos() as u64;
            phase.allocations += count;
        }
        self.started = now;
        self.allocations = allocations;
    }

    fn enter(&mut self, phase: Phase) -> Phase {
        self.account();
        self.totals[phase as usize].entries += 1;
        if let (Some(sites), Some(index)) = (&mut self.sites, self.site) {
            sites[index].phases[phase as usize].entries += 1;
        }
        std::mem::replace(&mut self.phase, phase)
    }
}

pub struct Capture(PhantomData<Rc<()>>);
impl Capture {
    pub fn start(counter: fn() -> u64) -> Self {
        Self::start_with_sites(counter, false)
    }

    pub fn start_with_sites(counter: fn() -> u64, sites: bool) -> Self {
        SAMPLE.with(|cell| {
            let mut slot = cell.borrow_mut();
            assert!(slot.is_none(), "cook captures cannot nest");
            *slot = Some(Sample {
                counter, phase: Phase::Other, started: Instant::now(),
                allocations: counter(), totals: [Totals::default(); PHASES.len()],
                sites: sites.then(Vec::new), site: None,
            });
        });
        Self(PhantomData)
    }

    pub fn finish(self) -> [Totals; PHASES.len()] {
        self.finish_with_sites().0
    }

    pub fn finish_with_sites(self) -> ([Totals; PHASES.len()], Vec<SiteTotals>) {
        SAMPLE.with(|cell| {
            let mut sample = cell.borrow_mut().take().expect("active cook capture");
            sample.account();
            (sample.totals, sample.sites.unwrap_or_default())
        })
    }
}

impl Drop for Capture {
    fn drop(&mut self) {
        SAMPLE.with(|cell| { cell.borrow_mut().take(); });
    }
}

pub struct Site(Option<Option<usize>>, PhantomData<Rc<()>>);

pub fn at_site(name: impl FnOnce() -> String) -> Site {
    let previous = SAMPLE.with(|cell| {
        let mut sample = cell.borrow_mut();
        let sample = sample.as_mut()?;
        sample.sites.as_ref()?;
        sample.account();
        let sites = sample.sites.as_mut().unwrap();
        let name = name();
        let index = sites.iter().position(|site| site.name == name).unwrap_or_else(|| {
            sites.push(SiteTotals { name, phases: [Totals::default(); PHASES.len()] });
            sites.len() - 1
        });
        // Do not attribute the sampler's own path lookup and storage.
        sample.started = Instant::now();
        sample.allocations = (sample.counter)();
        Some(sample.site.replace(index))
    });
    Site(previous, PhantomData)
}

impl Drop for Site {
    fn drop(&mut self) {
        if let Some(previous) = self.0 {
            SAMPLE.with(|cell| {
                if let Some(sample) = cell.borrow_mut().as_mut() {
                    sample.account();
                    sample.site = previous;
                }
            });
        }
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


#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;

    thread_local! {
        static COUNT: Cell<u64> = const { Cell::new(0) };
    }

    fn count() -> u64 { COUNT.with(Cell::get) }
    fn add(n: u64) { COUNT.with(|count| count.set(count.get() + n)); }

    #[test]
    fn site_allocations_are_exclusive_to_the_active_phase() {
        let capture = Capture::start_with_sites(count, true);
        add(3);
        {
            let _site = at_site(|| {
                add(13); // profiling overhead is ignored
                "solver/pressure".to_owned()
            });
            let _binding = enter(Phase::Binding);
            add(2);
            {
                let _encoding = enter(Phase::Encoding);
                add(5);
            }
            add(4);
        }
        let (totals, sites) = capture.finish_with_sites();
        assert_eq!(sites.len(), 1);
        assert_eq!(sites[0].name, "solver/pressure");
        assert_eq!(sites[0].phases[Phase::Binding as usize].allocations, 6);
        assert_eq!(sites[0].phases[Phase::Encoding as usize].allocations, 5);
        assert_eq!(totals[Phase::Other as usize].allocations, 3);
    }
}
