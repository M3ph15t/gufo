//! Bounded caches of compiled grammars. Compiling happens outside the locks,
//! so that unrelated requests proceed.

use std::hash::{DefaultHasher, Hash, Hasher};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError, RwLock};

use crate::error::Result;
use crate::grammar::Grammar;

const CAPACITY: usize = 16;

fn locked<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

/// The last grammars that were built, in the order they were.
pub struct Recent<Key>(Mutex<Vec<(Key, Arc<Grammar>)>>);

impl<Key: PartialEq> Recent<Key> {
    pub const fn new() -> Self {
        Self(Mutex::new(Vec::new()))
    }

    fn find(&self, key: &Key) -> Option<Arc<Grammar>> {
        locked(&self.0).iter().find(|(known, _)| known == key).map(|(_, found)| Arc::clone(found))
    }

    pub fn get_or(
        &self,
        key: Key,
        build: impl FnOnce(&Key) -> Result<Grammar>,
    ) -> Result<Arc<Grammar>> {
        if let Some(found) = self.find(&key) {
            return Ok(found);
        }
        let built = Arc::new(build(&key)?);
        let mut entries = locked(&self.0);
        if let Some((_, found)) = entries.iter().find(|(known, _)| *known == key) {
            return Ok(Arc::clone(found));
        }
        if entries.len() >= CAPACITY {
            entries.remove(0);
        }
        entries.push((key, Arc::clone(&built)));
        Ok(built)
    }
}

/// Grammars by schema and options. Protects schemas used twice within one
/// cache-sized window, and evicts one-offs by their key, not their age, so
/// that rotating through 17 tools does not evict the tool needed next on every
/// request.
pub struct Schemas<Options>(RwLock<Entries<Options>>);

struct Entries<Options> {
    /// In the order of their schemas, so that rotating through one tool more
    /// than fits does not evict the one needed next on every request.
    entries: Vec<Entry<Options>>,
    clock: u64,
    last_insert: u64,
    /// The keys' hashes of recent misses: an entry may be evicted before its
    /// second lookup. A collision can affect eviction, never a lookup.
    misses: [Option<u64>; CAPACITY],
}

struct Entry<Options> {
    hash: u64,
    schema: String,
    options: Options,
    grammar: Arc<Grammar>,
    last: u64,
    reused: bool,
}

impl<Options: Ord + Hash> Entries<Options> {
    /// Where the entry is, or belongs in the order of schemas.
    fn at(&self, schema: &str, options: &Options) -> std::result::Result<usize, usize> {
        self.entries.binary_search_by(|entry| {
            (entry.schema.as_str(), &entry.options).cmp(&(schema, options))
        })
    }

    fn find(&self, schema: &str, options: &Options) -> Option<usize> {
        self.at(schema, options).ok()
    }

    /// Once a schema has proved reusable since the last insertion, a hit
    /// changes nothing: a stable working set needs only the read lock.
    fn is_counted(&self, entry: &Entry<Options>) -> bool {
        entry.reused && entry.last >= self.last_insert
    }

    fn hit(&mut self, index: usize) -> Arc<Grammar> {
        if !self.is_counted(&self.entries[index]) {
            self.misses[self.clock as usize % CAPACITY] = None;
            self.clock += 1;
            let entry = &mut self.entries[index];
            entry.reused = self.clock - entry.last <= CAPACITY as u64;
            entry.last = self.clock;
        }
        Arc::clone(&self.entries[index].grammar)
    }

    fn insert(&mut self, mut entry: Entry<Options>) {
        entry.reused = self.misses.contains(&Some(entry.hash));
        self.misses[self.clock as usize % CAPACITY] = Some(entry.hash);
        self.clock += 1;
        entry.last = self.clock;
        self.last_insert = self.clock;
        let (Ok(at) | Err(at)) = self.at(&entry.schema, &entry.options);
        self.entries.insert(at, entry);
        if self.entries.len() > CAPACITY {
            // At most 15 older entries were touched in the last 16 recorded
            // accesses, so there is always one to evict.
            let clock = self.clock;
            let victim = self.entries.iter().position(|entry| {
                entry.last != clock && (!entry.reused || clock - entry.last >= CAPACITY as u64)
            });
            victim.map(|victim| self.entries.remove(victim));
        }
    }
}

impl<Options: Ord + Hash> Schemas<Options> {
    pub const fn new() -> Self {
        Self(RwLock::new(Entries {
            entries: Vec::new(),
            clock: 0,
            last_insert: 0,
            misses: [None; CAPACITY],
        }))
    }

    pub fn get_or(
        &self,
        schema: &str,
        options: Options,
        build: impl FnOnce(&Options) -> Result<Arc<Grammar>>,
    ) -> Result<Arc<Grammar>> {
        let mut hasher = DefaultHasher::new();
        (schema, &options).hash(&mut hasher);
        let hash = hasher.finish();
        {
            let entries = self.0.read().unwrap_or_else(PoisonError::into_inner);
            match entries.find(schema, &options) {
                Some(index) if entries.is_counted(&entries.entries[index]) => {
                    return Ok(Arc::clone(&entries.entries[index].grammar));
                }
                _ => {}
            }
        }
        let write = || self.0.write().unwrap_or_else(PoisonError::into_inner);
        let known = |entries: &mut Entries<Options>| {
            entries.find(schema, &options).map(|index| entries.hit(index))
        };
        if let Some(grammar) = known(&mut write()) {
            return Ok(grammar);
        }
        let grammar = build(&options)?;
        let mut entries = write();
        if let Some(grammar) = known(&mut entries) {
            return Ok(grammar);
        }
        entries.insert(Entry {
            hash,
            schema: schema.to_owned(),
            options,
            grammar: Arc::clone(&grammar),
            last: 0,
            reused: false,
        });
        Ok(grammar)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn build(count: &mut u32) -> Result<Arc<Grammar>> {
        *count += 1;
        Ok(Arc::default())
    }

    #[test]
    fn reuses_and_bounds_schemas() {
        let cache = Schemas::<bool>::new();
        let mut built = 0;
        let first = cache.get_or("{}", true, |_| build(&mut built)).unwrap();
        let again = cache.get_or("{}", true, |_| build(&mut built)).unwrap();
        assert!(Arc::ptr_eq(&first, &again));
        let other = cache.get_or("{}", false, |_| build(&mut built)).unwrap();
        assert!(!Arc::ptr_eq(&first, &other) && built == 2);
        // A schema in use outlasts any number of others.
        for i in 0..200 {
            cache.get_or(&format!("{{{i}}}"), true, |_| build(&mut built)).unwrap();
            let kept = cache.get_or("{}", true, |_| build(&mut built)).unwrap();
            assert!(Arc::ptr_eq(&first, &kept));
        }
        assert_eq!(built, 202);
        assert!(cache.0.read().unwrap().entries.len() <= CAPACITY);
    }

    #[test]
    fn rotating_one_more_schema_than_fit_keeps_most() {
        let cache = Schemas::<()>::new();
        let mut built = 0;
        for i in 0..170 {
            cache.get_or(&format!("{{{}}}", i % 17), (), |_| build(&mut built)).unwrap();
        }
        assert!(built < 60, "{built}");
    }

    #[test]
    fn failures_are_not_kept() {
        let recent = Recent::<u8>::new();
        assert!(recent.get_or(1, |_| crate::error::invalid("no")).is_err());
        let built = recent.get_or(1, |_| Ok(Grammar::default())).unwrap();
        assert!(Arc::ptr_eq(&built, &recent.get_or(1, |_| Ok(Grammar::default())).unwrap()));
    }
}
