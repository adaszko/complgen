use hashbrown::HashMap;

#[derive(Debug, PartialEq, Eq, Copy, Clone, Hash)]
pub struct StrId(u32);

impl StrId {
    pub fn from_u32(x: u32) -> Self {
        Self(x)
    }

    pub fn to_u32(&self) -> u32 {
        self.0
    }
}

pub struct Interner {
    map: HashMap<&'static str, StrId>,
    vec: Vec<&'static str>,
    buf: String,
    full: Vec<String>,
}

impl Interner {
    pub fn with_capacity(cap: usize) -> Self {
        let cap = cap.next_power_of_two();
        Self {
            map: Default::default(),
            vec: Default::default(),
            buf: String::with_capacity(cap),
            full: Default::default(),
        }
    }

    pub fn intern(&mut self, name: &str) -> StrId {
        if let Some(&id) = self.map.get(name) {
            return id;
        }

        let name = self.alloc(name);
        let id = StrId::from_u32(self.map.len() as u32);
        self.map.insert(name, id);
        self.vec.push(name);

        debug_assert!(self.lookup(id) == name);
        debug_assert!(self.intern(name) == id);

        id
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
