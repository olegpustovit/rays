//! Queue-local slots for solver state and published grids.
use std::sync::Arc;

struct Slot<T> {
    storage: T,
    last_use: i64,
    lease: Arc<()>,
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
    pub fn reserve<E>(
        &mut self, predecessor: Option<usize>, completed: i64, create: impl FnOnce() -> Result<T, E>,
    ) -> Result<usize, E> {
        let count = self.slots.len();
        for distance in 0..count {
            let index = (self.next + distance) % count;
            let slot = &self.slots[index];
            if Some(index) != predecessor && slot.last_use <= completed && Arc::strong_count(&slot.lease) == 1 {
                self.next = (index + 1) % count;
                return Ok(index);
            }
        }
        self.append(create()?);
        self.next = 0;
        Ok(count)
    }

    pub fn prime<E>(&mut self, count: usize, mut create: impl FnMut() -> Result<T, E>) -> Result<(), E> {
        while self.slots.len() < count { self.append(create()?); }
        Ok(())
    }

    fn append(&mut self, storage: T) {
        self.slots.push(Slot { storage, last_use: 0, lease: Arc::new(()) });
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
        self.slots.iter().all(|slot| slot.last_use <= completed && Arc::strong_count(&slot.lease) == 1)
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
}

#[cfg(test)]
mod tests {
    use super::SolverSlots;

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
}
