use std::cell::RefCell;
use std::rc::Rc;

use hashbrown::{HashMap, HashSet};

#[derive(Debug, PartialEq, Eq, Copy, Clone, Hash)]
pub struct StrId(u32);

impl StrId {
    pub const EMPTY: Self = Self(0);

    pub fn from_u32(x: u32) -> Self {
        Self(x)
    }

    pub fn to_u32(&self) -> u32 {
        self.0
    }
}

impl Default for StrId {
    fn default() -> Self {
        Self::EMPTY
    }
}

pub type StrIdMap<V> = HashMap<StrId, V>;
pub type StrIdSet = HashSet<StrId>;

pub struct Interner {
    map: HashMap<&'static str, StrId>,
    vec: Vec<&'static str>,
    buf: String,
    full: Vec<String>,
}

impl Default for Interner {
    fn default() -> Self {
        Self::with_capacity(1024)
    }
}

impl Interner {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn with_capacity(cap: usize) -> Self {
        let cap = cap.next_power_of_two();
        let mut interner = Self {
            map: Default::default(),
            vec: Default::default(),
            buf: String::with_capacity(cap),
            full: Default::default(),
        };
        let empty = interner.intern("");
        debug_assert_eq!(empty, StrId::EMPTY);
        interner
    }

    pub fn intern(&mut self, name: &str) -> StrId {
        if let Some(&id) = self.map.get(name) {
            return id;
        }

        let name = self.alloc(name);
        let id =
            StrId::from_u32(u32::try_from(self.map.len()).expect("interner capacity exceeded"));
        self.map.insert(name, id);
        self.vec.push(name);

        debug_assert!(self.lookup(id) == name);
        debug_assert!(self.intern(name) == id);

        id
    }

    pub fn get(&self, name: &str) -> Option<StrId> {
        self.map.get(name).copied()
    }

    pub fn lookup(&self, idx: StrId) -> &str {
        self.vec[idx.to_u32() as usize]
    }

    fn alloc(&mut self, name: &str) -> &'static str {
        unsafe {
            let cap = self.buf.capacity();
            if cap < self.buf.len() + name.len() {
                let new_cap = (cap.max(name.len()) + 1).next_power_of_two();
                let new_buf = String::with_capacity(new_cap);
                let old_buf = std::mem::replace(&mut self.buf, new_buf);
                self.full.push(old_buf);
            }

            let interned = {
                let start = self.buf.len();
                self.buf.push_str(name);
                &self.buf[start..]
            };

            &*(interned as *const str)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn empty_string_is_pre_interned() {
        let mut interner = Interner::new();
        assert_eq!(StrId::default(), StrId::EMPTY);
        assert_eq!(interner.lookup(StrId::EMPTY), "");
        assert_eq!(interner.get(""), Some(StrId::EMPTY));
        assert_eq!(interner.intern(""), StrId::EMPTY);
    }

    #[test]
    fn intern_deduplicates_and_get_does_not_insert() {
        let mut interner = Interner::default();
        assert_eq!(interner.get("foo"), None);

        let foo1 = interner.intern("foo");
        let bar = interner.intern("bar");
        let foo2 = interner.intern("foo");

        assert_eq!(foo1, foo2);
        assert_ne!(foo1, bar);
        assert_eq!(interner.get("foo"), Some(foo1));
        assert_eq!(interner.get("bar"), Some(bar));
        assert_eq!(interner.get("baz"), None);
        assert_eq!(interner.lookup(foo1), "foo");
        assert_eq!(interner.lookup(bar), "bar");
    }

    #[test]
    fn preserves_references_across_buffer_growth() {
        let mut interner = Interner::with_capacity(1);
        let strings: Vec<String> = (0..100).map(|i| format!("interned-string-{i}")).collect();
        let ids: Vec<StrId> = strings.iter().map(|s| interner.intern(s)).collect();

        assert!(!interner.full.is_empty());

        for (s, id) in strings.iter().zip(ids) {
            assert_eq!(interner.lookup(id), s);
            assert_eq!(interner.get(s), Some(id));
            assert_eq!(interner.intern(s), id);
        }
    }
}
