use super::*;

type PoolAliveFn = unsafe extern "C" fn(usize) -> bool;
pub(super) static POOL_STATUS: Mutex<(Option<PoolAliveFn>, usize)> = Mutex::new((None, 0));
static BINDING_STORE: Mutex<Option<BindingStore>> = Mutex::new(None);
static BINDING_FINISHED: Condvar = Condvar::new();

pub(super) fn binding_store() -> std::sync::MutexGuard<'static, Option<BindingStore>> {
    BINDING_STORE.lock().unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock())
}

pub(super) enum BindClaim {
    NoStore,
    Bound,
    Compile(String),
}

pub(super) fn claim_binding(hv: u64, name: Option<&str>) -> BindClaim {
    let mut guard = binding_store();
    loop {
        let Some(store) = guard.as_mut() else { return BindClaim::NoStore };
        if store.name_if_bound(hv, name) {
            return BindClaim::Bound;
        }
        if store.compiling.insert(hv) {
            return BindClaim::Compile(store.base_dir.clone());
        }
        guard = BINDING_FINISHED.wait(guard).unwrap_or_else(|_| morloc_runtime_types::panic::poisoned_lock());
    }
}

pub(super) fn finish_binding(hv: u64, expr: &str, name: Option<&str>, artifact_dir: Option<String>) {
    if let Some(store) = binding_store().as_mut() {
        store.compiling.remove(&hv);
        if let Some(dir) = artifact_dir {
            store.insert(hv, expr, dir, name);
        }
    }
    BINDING_FINISHED.notify_all();
}

pub(super) struct BindingEntry {
    hash: u64,
    expr: String,
    #[allow(dead_code)]
    artifact_dir: String,
    pub(super) type_sig: Option<String>,
    names: Vec<String>,
}

pub struct BindingStore {
    entries: HashMap<u64, BindingEntry>,
    /// Index from name -> hash for name-based lookup
    name_index: HashMap<String, u64>,
    base_dir: String,
    compiling: std::collections::HashSet<u64>,
}

impl BindingStore {
    pub(super) fn new(base_dir: &str) -> Self {
        let _ = std::fs::create_dir_all(base_dir);
        BindingStore {
            entries: HashMap::new(),
            name_index: HashMap::new(),
            base_dir: base_dir.to_string(),
            compiling: std::collections::HashSet::new(),
        }
    }

    pub(super) fn lookup_hash(&self, hash: u64) -> Option<&BindingEntry> {
        self.entries.get(&hash)
    }

    pub(super) fn lookup_name(&self, name: &str) -> Option<&BindingEntry> {
        let hash = self.name_index.get(name)?;
        self.entries.get(hash)
    }

    fn add_name(&mut self, hash: u64, name: &str) {
        if let Some(entry) = self.entries.get_mut(&hash) {
            if !entry.names.contains(&name.to_string()) {
                entry.names.push(name.to_string());
            }
        }
        self.name_index.insert(name.to_string(), hash);
    }

    fn name_if_bound(&mut self, hv: u64, name: Option<&str>) -> bool {
        if !self.entries.contains_key(&hv) {
            return false;
        }
        if let Some(n) = name {
            self.add_name(hv, n);
        }
        true
    }

    fn insert(&mut self, hv: u64, expr: &str, artifact_dir: String, name: Option<&str>) {
        self.entries.entry(hv).or_insert_with(|| BindingEntry {
            hash: hv,
            expr: expr.to_string(),
            artifact_dir,
            type_sig: None,
            names: Vec::new(),
        });
        if let Some(n) = name {
            self.add_name(hv, n);
        }
    }

    pub(super) fn list_json(&self) -> String {
        #[derive(serde::Serialize)]
        struct BindingInfo {
            hash: String,
            expr: String,
            #[serde(skip_serializing_if = "Option::is_none")]
            r#type: Option<String>,
            names: Vec<String>,
        }
        #[derive(serde::Serialize)]
        struct BindingsList {
            bindings: Vec<BindingInfo>,
        }
        let bindings: Vec<BindingInfo> = self
            .entries
            .values()
            .map(|e| BindingInfo {
                hash: format!("{:016x}", e.hash),
                expr: e.expr.clone(),
                r#type: e.type_sig.clone(),
                names: e.names.clone(),
            })
            .collect();
        serde_json::to_string(&BindingsList { bindings }).unwrap_or_default()
    }

    pub(super) fn unbind(&mut self, name: &str) -> bool {
        let hash = match self.name_index.remove(name) {
            Some(h) => h,
            None => return false,
        };
        if let Some(entry) = self.entries.get_mut(&hash) {
            entry.names.retain(|n| n != name);
        }
        true
    }
}
