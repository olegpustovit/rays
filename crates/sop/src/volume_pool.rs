//! Bounded LRU pool for cooked volumes, matching the 64-entry cap of workspace images and charging
//! each unique grid once on the process memory ledger (specification/volume.md section 7).
use std::collections::HashMap;

use mem::Owner;

use crate::volume;

/// Default maximum number of cached volumes (matches workspace image pool cap).
pub const DEFAULT_MAX_ENTRIES: usize = 64;
/// Default maximum retained grid bytes across pooled volumes (256 MiB).
pub const DEFAULT_MAX_BYTES: i64 = 256 * 1024 * 1024;

/// Bounded volume pool with LRU eviction and shared-grid ledger accounting.
/// ponytail: linear LRU scan over at most 64 entries; replace with an indexed deque if max_entries grows past 256.
pub struct Pool {
    max_entries: usize,
    max_bytes: i64,
    entries: Vec<(u64, volume::T)>,
    grid_refs: HashMap<i64, (i64, usize)>,
    bytes: i64,
    owner: Owner,
}

impl Default for Pool {
    fn default() -> Self {
        Self::new(DEFAULT_MAX_ENTRIES, DEFAULT_MAX_BYTES)
    }
}

impl Pool {
    pub fn new(max_entries: usize, max_bytes: i64) -> Self {
        Self {
            max_entries,
            max_bytes: max_bytes.max(0),
            entries: Vec::new(),
            grid_refs: HashMap::new(),
            bytes: 0,
            owner: lru::cache("sop.volume_pool"),
        }
    }

    pub fn len(&self) -> usize { self.entries.len() }
    pub fn is_empty(&self) -> bool { self.entries.is_empty() }
    pub fn bytes(&self) -> i64 { self.bytes }
    pub fn max_entries(&self) -> usize { self.max_entries }
    pub fn max_bytes(&self) -> i64 { self.max_bytes }
    pub fn owner(&self) -> &Owner { &self.owner }

    fn retain_volume(&mut self, v: &volume::T) {
        for (id, size) in volume::payload_components(v) {
            match self.grid_refs.get_mut(&id) {
                Some((_, refs)) => *refs += 1,
                None => {
                    self.grid_refs.insert(id, (size, 1));
                    self.bytes += size;
                    mem::charge(&self.owner, size);
                }
            }
        }
    }

    fn release_volume(&mut self, v: &volume::T) {
        for (id, _) in volume::payload_components(v) {
            if let Some((size, refs)) = self.grid_refs.get_mut(&id) {
                if *refs <= 1 {
                    let size = *size;
                    self.grid_refs.remove(&id);
                    self.bytes -= size;
                    mem::release(&self.owner, size);
                } else {
                    *refs -= 1;
                }
            }
        }
    }

    /// Look up a cached volume and promote it to most-recently-used.
    pub fn get(&mut self, key: u64) -> Option<volume::T> {
        let index = self.entries.iter().position(|(k, _)| *k == key)?;
        let entry = self.entries.remove(index);
        let value = entry.1.clone();
        self.entries.push(entry);
        Some(value)
    }

    /// Insert or replace a volume under `key`. Entries larger than `max_bytes` or when
    /// `max_entries == 0` are not retained so the pool never exceeds its byte ceiling.
    pub fn insert(&mut self, key: u64, value: volume::T) -> bool {
        if let Some(index) = self.entries.iter().position(|(k, _)| *k == key) {
            let (_, old) = self.entries.remove(index);
            self.release_volume(&old);
        }
        let volume_bytes = volume::payload_bytes(&value);
        if self.max_entries == 0 || volume_bytes > self.max_bytes {
            return false;
        }
        self.retain_volume(&value);
        self.entries.push((key, value));
        while self.entries.len() > self.max_entries || self.bytes > self.max_bytes {
            if let Some((_, oldest)) = self.entries.first().cloned() {
                self.entries.remove(0);
                self.release_volume(&oldest);
            } else {
                break;
            }
        }
        true
    }

    /// Evict oldest entries until retained bytes are at or below `target_bytes`.
    pub fn evict_to(&mut self, target_bytes: i64) -> usize {
        let target = target_bytes.max(0);
        let mut evicted = 0;
        while self.bytes > target && !self.entries.is_empty() {
            let (_, oldest) = self.entries.remove(0);
            self.release_volume(&oldest);
            evicted += 1;
        }
        evicted
    }

    pub fn clear(&mut self) {
        let old = std::mem::take(&mut self.entries);
        for (_, v) in old {
            self.release_volume(&v);
        }
    }
}

impl Drop for Pool {
    fn drop(&mut self) {
        self.clear();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pool_enforces_entry_and_byte_caps_and_deduplicates_shared_grids() {
        let mut pool = Pool::default();
        let base_ledger = mem::bytes(pool.owner());
        for i in 0..70u64 {
            let v = volume::ramp([2, 2, 2]).unwrap();
            assert!(pool.insert(i, v));
        }
        assert_eq!(pool.len(), DEFAULT_MAX_ENTRIES);
        assert!(pool.get(0).is_none(), "oldest entries were evicted");
        assert!(pool.get(69).is_some(), "newest entry retained");

        // Shared grid between two pooled volumes is charged once on the ledger.
        let mut shared_pool = Pool::new(8, 1024 * 1024);
        let before = mem::bytes(shared_pool.owner());
        let v1 = volume::ramp([4, 4, 4]).unwrap();
        let shared_density = volume::find(&v1, "density").unwrap().clone();
        let v2 = volume::create(
            volume::resolution(&v1),
            volume::origin(&v1),
            volume::size(&v1),
            vec![("density".into(), shared_density)],
        )
        .unwrap();
        let v1_bytes = volume::payload_bytes(&v1);
        assert!(shared_pool.insert(1, v1));
        assert!(shared_pool.insert(2, v2));
        assert_eq!(shared_pool.bytes(), v1_bytes, "shared density grid must be charged once");
        assert_eq!(mem::bytes(shared_pool.owner()) - before, v1_bytes);

        // Byte cap evicts oldest and refuses oversized entries.
        let mut tight = Pool::new(64, v1_bytes);
        let a = volume::ramp([4, 4, 4]).unwrap();
        let b = volume::ramp([4, 4, 4]).unwrap();
        assert!(tight.insert(1, a));
        assert!(tight.insert(2, b));
        assert_eq!(tight.len(), 1);
        assert!(tight.get(1).is_none() && tight.get(2).is_some());
        let oversized = volume::ramp([8, 8, 8]).unwrap();
        assert!(!tight.insert(3, oversized));
        assert!(tight.bytes() <= tight.max_bytes());

        drop(tight);
        drop(shared_pool);
        drop(pool);
        assert_eq!(mem::bytes(&lru::cache("sop.volume_pool")), base_ledger);
    }
}
