//! Queue-local slots for solver state and published grids.
use std::any::Any;
use std::rc::Rc;
use std::sync::Arc;

use flow_ir::flow_ir::gpu::Replay;
use ogpu_core::backend::Buffer;
use rays_diagnostic::Diagnostic;

/// A published step the ring keeps for replay. It holds `holders` clones of its slot's lease (a volume's device
/// grids each hold one), counted when it is cached. The slot is free to replay when the ring, the cache, those
/// clones and nothing else hold it: `cache == 1`, `lease == 1 + holders`, and `idle()`. A reader clone of the payload
/// or of the lease makes a count higher or the step not idle, so the slot is busy and the step takes the miss path.
pub type Cached = Arc<dyn Replay>;

/// A slot's published grids, one entry per step output (None for one the step does not publish).
pub type Publication = Vec<Option<Buffer>>;

/// A compute recording for one ordered slot pair; the owner downcasts it to its own type.
pub type Recorded = Rc<dyn Any>;

struct Slot {
    storage: Publication,
    last_use: i64,
    lease: Arc<()>,
    cache: Option<Cached>,
    holders: usize,
}

impl Slot {
    /// The cache is the only holder of the slot's contents besides the ring.
    fn cache_only(&self) -> bool {
        self.cache.as_ref().is_some_and(|cache| {
            Arc::strong_count(cache) == 1 && Arc::strong_count(&self.lease) == 1 + self.holders && cache.idle()
        })
    }

    /// No holder outside the ring, or only its own cache (which a writer may then drop).
    fn lease_free(&self) -> bool {
        Arc::strong_count(&self.lease) == 1 || self.cache_only()
    }
}

/// Keeps a slot's contents stable independently of the GPU retirement epoch.
/// Clones can travel with volume readers, while the slot itself stays on the
/// GPU owner thread.
#[derive(Clone, Debug)]
pub struct SlotLease(Arc<()>);

impl SlotLease {
    pub fn same_slot(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

/// A slot index stays valid as the ring grows. Recordings occupy at most one
/// entry for each ordered pair of slots.
#[derive(Default)]
pub struct SolverSlots {
    slots: Vec<Slot>,
    recordings: Vec<Vec<Option<Recorded>>>,
    next: usize,
}

impl SolverSlots {
    pub fn len(&self) -> usize {
        self.slots.len()
    }

    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    pub fn storage(&self, slot: usize) -> &Publication {
        &self.slots[slot].storage
    }

    /// Choose a destination whose readers and queued uses have both retired.
    /// The caller records or submits the step before reserving another slot.
    /// The step overwrites the slot's contents, so a cache held only by the ring is dropped here.
    pub fn reserve(
        &mut self, predecessor: Option<usize>, completed: i64, create: &mut dyn FnMut() -> Result<Publication, Diagnostic>,
    ) -> Result<usize, Diagnostic> {
        let count = self.slots.len();
        for distance in 0..count {
            let index = (self.next + distance) % count;
            if Some(index) != predecessor && self.slots[index].last_use <= completed && self.slots[index].lease_free() {
                self.slots[index].cache = None;
                self.slots[index].holders = 0;
                self.next = (index + 1) % count;
                return Ok(index);
            }
        }
        self.append(create()?);
        self.next = 0;
        Ok(count)
    }

    /// Whether a replay may write `index` now: its cache is the only holder and its queued uses have retired.
    /// A busy slot is never waited for; the caller takes the miss path.
    pub fn replay_free(&self, index: usize, predecessor: Option<usize>, completed: i64) -> bool {
        Some(index) != predecessor && index < self.slots.len()
            && self.slots[index].last_use <= completed && self.slots[index].cache_only()
    }

    /// Keep `payload` as the published contents of `index` for replay; `holders` is how many lease clones it holds.
    pub fn cache(&mut self, index: usize, payload: Cached, holders: usize) {
        self.slots[index].cache = Some(payload);
        self.slots[index].holders = holders;
    }

    pub fn cached(&self, index: usize) -> Option<&Cached> {
        self.slots[index].cache.as_ref()
    }

    /// The slot's lease count, its ring holder included.
    pub fn lease_count(&self, index: usize) -> usize {
        Arc::strong_count(&self.slots[index].lease)
    }

    pub fn prime(&mut self, count: usize, create: &mut dyn FnMut() -> Result<Publication, Diagnostic>) -> Result<(), Diagnostic> {
        while self.slots.len() < count { self.append(create()?); }
        Ok(())
    }

    fn append(&mut self, storage: Publication) {
        self.slots.push(Slot { storage, last_use: 0, lease: Arc::new(()), cache: None, holders: 0 });
        for row in &mut self.recordings { row.push(None); }
        self.recordings.push((0..self.slots.len()).map(|_| None).collect());
    }

    /// Mark both the source's read and the destination's write. The returned
    /// lease can be published after the caller validates the step's status.
    pub fn submit(&mut self, predecessor: Option<usize>, destination: usize, epoch: i64) -> SlotLease {
        if let Some(predecessor) = predecessor {
            let slot = &mut self.slots[predecessor];
            slot.last_use = slot.last_use.max(epoch);
        }
        let slot = &mut self.slots[destination];
        slot.last_use = slot.last_use.max(epoch);
        SlotLease(Arc::clone(&slot.lease))
    }

    pub fn mark_used(&mut self, slot: usize, epoch: i64) {
        self.slots[slot].last_use = self.slots[slot].last_use.max(epoch);
    }

    pub fn retired(&self, completed: i64) -> bool {
        self.slots.iter().all(|slot| slot.last_use <= completed && slot.lease_free())
    }

    /// Empties the ring, handing each slot's storage to `each`.
    pub fn drain_storage(&mut self, each: &mut dyn FnMut(Publication)) {
        self.recordings.clear();
        self.next = 0;
        for slot in self.slots.drain(..) { each(slot.storage); }
    }

    pub fn recording(&self, predecessor: usize, destination: usize) -> Option<&Recorded> {
        self.recordings[predecessor][destination].as_ref()
    }

    pub fn store_recording(&mut self, predecessor: usize, destination: usize, recording: Recorded) {
        self.recordings[predecessor][destination] = Some(recording);
    }

    /// Shape, parameter or graph changes invalidate every pair. Slots remain
    /// leased until their previous readers and GPU epochs retire.
    pub fn clear_recordings(&mut self) {
        for row in &mut self.recordings {
            for recording in row {
                *recording = None;
            }
        }
    }

    /// Drop every cached payload: an edit, a plan change or a re-record makes its contents stale.
    pub fn clear_caches(&mut self) {
        for slot in &mut self.slots {
            slot.cache = None;
            slot.holders = 0;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Cached, Publication, Replay, SlotLease, SolverSlots};
    use rays_diagnostic::Diagnostic;
    use std::any::Any;
    use std::rc::Rc;
    use std::sync::Arc;

    fn storage() -> Result<Publication, Diagnostic> { Ok(Vec::new()) }
    fn refused() -> Result<Publication, Diagnostic> { Err(flow_syntax::value::fail("E_TEST", "no new slot")) }

    /// A published payload that holds one lease of its slot, as a volume's device grids do.
    struct Held(#[allow(dead_code)] SlotLease);

    impl Replay for Held {
        fn idle(&self) -> bool {
            true
        }
        fn as_any(&self) -> &dyn Any {
            self
        }
    }

    fn payload(lease: SlotLease) -> Cached {
        Arc::new(Held(lease))
    }

    #[test]
    fn solver_slots_grow_for_readers_and_queue_epochs() {
        let mut slots = SolverSlots::default();
        let first = slots.reserve(None, 0, &mut storage).unwrap();
        let reader = slots.submit(None, first, 1);
        let second = slots.reserve(Some(first), 1, &mut storage).unwrap();
        slots.store_recording(first, second, Rc::new(42));
        let second_reader = slots.submit(Some(first), second, 2);

        // Signalling the write does not revoke a reader on the old slot.
        let third = slots.reserve(Some(second), 2, &mut storage).unwrap();
        assert_ne!(third, first);
        assert_eq!(slots.len(), 3);
        assert_eq!(slots.recording(first, second).and_then(|recorded| recorded.downcast_ref::<i32>()), Some(&42));
        assert!(slots.recording(second, first).is_none());
        drop(reader);
        drop(second_reader);

        // The predecessor's read continues to pin its buffer after the lease is dropped.
        let third_reader = slots.submit(Some(second), third, 3);
        let destination = slots.reserve(Some(third), 2, &mut refused).unwrap();
        assert_eq!(destination, first);
        let first_reader = slots.submit(Some(third), destination, 4);
        assert!(slots.reserve(Some(first), 2, &mut refused).is_err());
        assert_eq!(slots.reserve(Some(first), 3, &mut refused).unwrap(), second);
        assert!(!first_reader.same_slot(&third_reader));
        slots.clear_recordings();
        assert!(slots.recording(first, second).is_none());
    }

    #[test]
    fn reader_of_a_cached_payload_blocks_replay_until_it_is_dropped() {
        let mut slots = SolverSlots::default();
        let index = slots.reserve(None, 0, &mut storage).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, payload(lease), 1);
        assert!(slots.replay_free(index, None, 1), "the ring's cache alone may be replayed");

        let reader = Arc::clone(slots.cached(index).unwrap());
        assert!(!slots.replay_free(index, None, 1), "an external reader of the payload pins the slot");
        assert!(slots.reserve(None, 1, &mut refused).is_err(), "a miss does not take a pinned slot either");
        drop(reader);
        assert!(slots.replay_free(index, None, 1));
    }

    #[test]
    fn miss_takes_a_cache_only_slot_and_drops_its_payload() {
        let mut slots = SolverSlots::default();
        let index = slots.reserve(None, 0, &mut storage).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, payload(lease), 1);
        assert_eq!(slots.reserve(None, 1, &mut refused).unwrap(), index);
        assert!(slots.cached(index).is_none());
        // With the cache gone the lease is the ring's alone again, so the old rule applies.
        let lease = slots.submit(None, index, 2);
        assert!(!slots.replay_free(index, None, 2));
        drop(lease);
    }

    #[test]
    fn a_reader_of_the_lease_itself_blocks_replay_and_miss() {
        let mut slots = SolverSlots::default();
        let index = slots.reserve(None, 0, &mut storage).unwrap();
        let cached = slots.submit(None, index, 1);
        let extra = cached.clone();
        slots.cache(index, payload(cached), 1);
        assert!(!slots.replay_free(index, None, 1));
        assert_eq!(slots.reserve(None, 1, &mut storage).unwrap(), 1, "a miss grows the ring past a busy slot");
        drop(extra);
        slots.clear_caches();
        assert!(slots.cached(index).is_none());
    }

    #[test]
    fn a_step_that_is_not_idle_blocks_replay_and_miss() {
        struct Busy(#[allow(dead_code)] SlotLease);
        impl Replay for Busy {
            fn idle(&self) -> bool {
                false
            }
            fn as_any(&self) -> &dyn Any {
                self
            }
        }
        let mut slots = SolverSlots::default();
        let index = slots.reserve(None, 0, &mut storage).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, Arc::new(Busy(lease)), 1);
        assert!(!slots.replay_free(index, None, 1), "a payload still in use is never replayed into");
        assert_ne!(slots.reserve(None, 1, &mut storage).unwrap(), index, "nor reused by a miss");
    }
}
