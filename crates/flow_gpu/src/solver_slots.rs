//! Queue-local slots for solver state and published grids.
use std::sync::Arc;

use flow_ir::flow_ir::gpu::Replay;

/// A published step the ring keeps for replay. It holds `holders` clones of its slot's lease (a volume's device
/// grids each hold one), counted when it is cached. The slot is free to replay when the ring, the cache, those
/// clones and nothing else hold it: `cache == 1`, `lease == 1 + holders`, and `idle()`. A reader clone of the payload
/// or of the lease makes a count higher or the step not idle, so the slot is busy and the step takes the miss path.
pub type Cached = Arc<dyn Replay>;

struct Slot<T> {
    storage: T,
    last_use: i64,
    lease: Arc<()>,
    cache: Option<Cached>,
    holders: usize,
}

impl<T> Slot<T> {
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
pub struct SolverSlots<T, R> {
    slots: Vec<Slot<T>>,
    recordings: Vec<Vec<Option<R>>>,
    next: usize,
}

impl<T, R> Default for SolverSlots<T, R> {
    fn default() -> Self {
        Self { slots: Vec::new(), recordings: Vec::new(), next: 0 }
    }
}

impl<T, R> SolverSlots<T, R> {
    pub fn len(&self) -> usize {
        self.slots.len()
    }

    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    pub fn storage(&self, slot: usize) -> &T {
        &self.slots[slot].storage
    }

    /// Choose a destination whose readers and queued uses have both retired.
    /// The caller records or submits the step before reserving another slot.
    /// The step overwrites the slot's contents, so a cache held only by the ring is dropped here.
    pub fn reserve<E>(
        &mut self, predecessor: Option<usize>, completed: i64, create: impl FnOnce() -> Result<T, E>,
    ) -> Result<usize, E> {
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

    pub fn prime<E>(&mut self, count: usize, mut create: impl FnMut() -> Result<T, E>) -> Result<(), E> {
        while self.slots.len() < count { self.append(create()?); }
        Ok(())
    }

    fn append(&mut self, storage: T) {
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

    pub fn drain_storage(&mut self) -> impl Iterator<Item = T> + '_ {
        self.recordings.clear();
        self.next = 0;
        self.slots.drain(..).map(|slot| slot.storage)
    }

    pub fn recording(&self, predecessor: usize, destination: usize) -> Option<&R> {
        self.recordings[predecessor][destination].as_ref()
    }

    pub fn store_recording(&mut self, predecessor: usize, destination: usize, recording: R) {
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
    use super::{Cached, Replay, SlotLease, SolverSlots};
    use std::any::Any;
    use std::sync::Arc;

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
        let mut slots = SolverSlots::<_, i32>::default();
        let create = || Ok::<_, ()>(10);
        let first = slots.reserve(None, 0, create).unwrap();
        let reader = slots.submit(None, first, 1);
        let second = slots.reserve(Some(first), 1, create).unwrap();
        slots.store_recording(first, second, 42);
        let second_reader = slots.submit(Some(first), second, 2);

        // Signalling the write does not revoke a reader on the old slot.
        let third = slots.reserve(Some(second), 2, create).unwrap();
        assert_ne!(third, first);
        assert_eq!(slots.len(), 3);
        assert_eq!(slots.recording(first, second), Some(&42));
        assert_eq!(slots.recording(second, first), None);
        drop(reader);
        drop(second_reader);

        // The predecessor's read continues to pin its buffer after the lease is dropped.
        let third_reader = slots.submit(Some(second), third, 3);
        let destination = slots.reserve(Some(third), 2, || Err(())).unwrap();
        assert_eq!(destination, first);
        let first_reader = slots.submit(Some(third), destination, 4);
        assert_eq!(slots.reserve(Some(first), 2, || Err(())), Err(()));
        assert_eq!(slots.reserve(Some(first), 3, || Err(())).unwrap(), second);
        assert!(!first_reader.same_slot(&third_reader));
        slots.clear_recordings();
        assert_eq!(slots.recording(first, second), None);
    }

    #[test]
    fn reader_of_a_cached_payload_blocks_replay_until_it_is_dropped() {
        let mut slots = SolverSlots::<_, i32>::default();
        let create = || Ok::<_, ()>(10);
        let index = slots.reserve(None, 0, create).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, payload(lease), 1);
        assert!(slots.replay_free(index, None, 1), "the ring's cache alone may be replayed");

        let reader = Arc::clone(slots.cached(index).unwrap());
        assert!(!slots.replay_free(index, None, 1), "an external reader of the payload pins the slot");
        assert_eq!(slots.reserve(None, 1, || Err(())), Err(()), "a miss does not take a pinned slot either");
        drop(reader);
        assert!(slots.replay_free(index, None, 1));
    }

    #[test]
    fn miss_takes_a_cache_only_slot_and_drops_its_payload() {
        let mut slots = SolverSlots::<_, i32>::default();
        let create = || Ok::<_, ()>(10);
        let index = slots.reserve(None, 0, create).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, payload(lease), 1);
        assert_eq!(slots.reserve(None, 1, || Err(())).unwrap(), index);
        assert!(slots.cached(index).is_none());
        // With the cache gone the lease is the ring's alone again, so the old rule applies.
        let lease = slots.submit(None, index, 2);
        assert!(!slots.replay_free(index, None, 2));
        drop(lease);
    }

    #[test]
    fn a_reader_of_the_lease_itself_blocks_replay_and_miss() {
        let mut slots = SolverSlots::<_, i32>::default();
        let create = || Ok::<_, ()>(10);
        let index = slots.reserve(None, 0, create).unwrap();
        let cached = slots.submit(None, index, 1);
        let extra = cached.clone();
        slots.cache(index, payload(cached), 1);
        assert!(!slots.replay_free(index, None, 1));
        assert_eq!(slots.reserve(None, 1, create).unwrap(), 1, "a miss grows the ring past a busy slot");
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
        let mut slots = SolverSlots::<_, i32>::default();
        let create = || Ok::<_, ()>(10);
        let index = slots.reserve(None, 0, create).unwrap();
        let lease = slots.submit(None, index, 1);
        slots.cache(index, Arc::new(Busy(lease)), 1);
        assert!(!slots.replay_free(index, None, 1), "a payload still in use is never replayed into");
        assert_ne!(slots.reserve(None, 1, create).unwrap(), index, "nor reused by a miss");
    }
}
