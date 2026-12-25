use quote::ToTokens;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use syn::visit::Visit;

const CRATES: &[&str] = &["morloc-runtime", "morloc-runtime-types", "rustmorloc", "morloc-nexus", "morloc-manifest"];
const PREPARE_HANDLERS: &[&str] = &["prepare_fork_body"];
const MAX_DEVIATING_ROWS: usize = 2;
const MAX_ENV_READS: usize = 12;
const PID_READ_SITES: &[&str] = &[
    "morloc-runtime/crash.rs::fatal",
    "morloc-runtime/fork_policy.rs::thread_count",
    "morloc-runtime/lifeline.rs::create",
    "morloc-runtime/lifeline.rs::teardown",
    "morloc-runtime/log.rs::pool_pid",
    "morloc-runtime/packet_ffi.rs::make_file_data_packet_voidstar",
    "morloc-runtime/run.rs::publish_run",
    "morloc-runtime/run.rs::gen_id",
    "morloc-runtime/slurm_ffi.rs::make_job_dir",
    "morloc-runtime/stream/close.rs::shared_close_handle_with_status",
    "morloc-runtime/stream/slot.rs::allocate_slot_cas",
    "morloc-runtime-types/process.rs::own_start_time",
    "morloc-runtime/stream/stdio.rs::verify_stdio_opener_pid",
    "morloc-runtime/custody.rs::push_with",
    "morloc-runtime/custody.rs::take_custody",
    "morloc-runtime/custody.rs::open",
    "morloc-runtime-types/process.rs::token",
    "morloc-runtime-types/recoverable_lock.rs::ensure_ready",
    "morloc-nexus/process.rs::make_run_dir",
    "morloc-nexus/process.rs::make_job_hash",
    "morloc-nexus/runlog.rs::render",
    "morloc-nexus/stdio_server.rs::start",
    "morloc-nexus/stdio_server.rs::assert_nexus_pid",
    "morloc-nexus/lib.rs::run_call_packet",
    "morloc-nexus/process.rs::init_shm",
    "morloc-nexus/mcp.rs::new_session_id",
    "morloc-runtime/ipc_ffi.rs::recv",
    "morloc-runtime/fork_pool.rs::worker",
    "morloc-runtime/stream/open.rs::is_this_process",
    "morloc-runtime/daemon_ffi/server.rs::write_port_file_atomic",
    "morloc-runtime/ipc_ffi.rs::accept_or_watch",
    "morloc-runtime/ipc_ffi.rs::try_answer_ping",
    "morloc-runtime/ipc_ffi.rs::close_socket",
    "morloc-runtime/ipc_ffi.rs::send_and_receive_over_socket",
    "morloc-runtime/utility.rs::create_beside",
];
const BINDER_PID_READS: &[(&str, usize)] = &[("binders/r/rmorloc.c", 1)];
const CLASSES: &[&str] = &[
    "held", "reset", "unreachable", "exec-only", "startup", "lazy", "fork-scoped", "counter", "thread",
    "instance", "paired", "test-only",
];

fn rust_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap().to_path_buf()
}

fn repo_root() -> PathBuf {
    rust_root().parent().unwrap().to_path_buf()
}

/// Where each crate the rules scan lives: the runtime workspace's members in
/// runtime, and the Rust language binding with the other bindings.
fn crate_dir(krate: &str) -> PathBuf {
    match krate {
        "rustmorloc" => repo_root().join("binders/rust/rustmorloc"),
        k => rust_root().join(k),
    }
}

fn model_dir() -> PathBuf {
    repo_root().join("model").join("runtime")
}

fn walk(dir: &Path, exts: &[&str], skip: &[&str]) -> Vec<PathBuf> {
    fn go(dir: &Path, exts: &[&str], skip: &[&str], out: &mut Vec<PathBuf>) {
        for e in std::fs::read_dir(dir).unwrap() {
            let p = e.unwrap().path();
            if skip.iter().any(|k| p.to_string_lossy().contains(k)) {
                continue;
            }
            if p.is_dir() {
                go(&p, exts, skip, out);
            } else if p.extension().is_some_and(|x| exts.iter().any(|e| x == *e)) {
                out.push(p);
            }
        }
    }
    let mut out = Vec::new();
    go(dir, exts, skip, &mut out);
    out.sort();
    out
}

/// Names of the golden test directories (those holding a Makefile) anywhere
/// under the grouped golden tree.
fn golden_test_names(dir: &Path) -> HashSet<String> {
    fn go(dir: &Path, out: &mut HashSet<String>) {
        if dir.join("Makefile").exists() {
            if let Some(name) = dir.file_name() {
                out.insert(name.to_string_lossy().into_owned());
            }
            return;
        }
        for e in std::fs::read_dir(dir).unwrap() {
            let p = e.unwrap().path();
            let hidden = p.file_name().is_some_and(|n| n.to_string_lossy().starts_with('.'));
            if p.is_dir() && !hidden {
                go(&p, out);
            }
        }
    }
    let mut out = HashSet::new();
    go(dir, &mut out);
    out
}

fn rust_sources() -> Vec<PathBuf> {
    CRATES.iter().flat_map(|k| walk(&crate_dir(k).join("src"), &["rs"], &[])).collect()
}

/// The files of `module` (a path below `src`, such as `stream`) of `krate`:
/// its own file and those of all its submodules.
fn module_files(krate: &str, module: &str) -> Vec<PathBuf> {
    let src = crate_dir(krate).join("src");
    let dir = src.join(module);
    let mut files: Vec<PathBuf> = [src.join(format!("{module}.rs"))].into_iter().filter(|p| p.is_file()).collect();
    if dir.is_dir() {
        files.extend(walk(&dir, &["rs"], &[]));
    }
    assert!(!files.is_empty(), "{krate} has no module {module}");
    files
}

/// The module path (`stream::slot_lock`) of a file, given relative to `src`.
fn module_path(rel: &Path) -> String {
    let mut parts: Vec<String> = rel.with_extension("").iter().map(|c| c.to_string_lossy().into_owned()).collect();
    let root = parts.len() == 1 && matches!(parts[0].as_str(), "lib" | "main");
    if root || parts.last().is_some_and(|p| p == "mod") {
        parts.pop();
    }
    parts.join("::")
}

/// Whether the file `new` holds the module of the file `old` or one of
/// its submodules (`a/stream.rs` -> `a/stream/slot_lock.rs`).
fn within_module(old: &str, new: &str) -> bool {
    let root = old.matches('/').count() == 1 && (old.ends_with("/lib.rs") || old.ends_with("/main.rs"));
    let dir = old.strip_suffix("/mod.rs").or_else(|| old.rsplit_once('.').map(|(d, _)| d));
    !root && dir.is_some_and(|d| new.starts_with(&format!("{d}/")))
}

/// The site keys (`file::rest`) in `gone` whose `rest` is found in `new`
/// under a file of the old file's module, as `old -> new`.
fn moves(gone: &[&str], new: &[&str]) -> Vec<String> {
    gone.iter()
        .filter_map(|g| {
            let (old_file, rest) = g.split_once("::")?;
            new.iter()
                .find(|n| n.split_once("::").is_some_and(|(f, r)| r == rest && within_module(old_file, f)))
                .map(|n| format!("{g} -> {n}"))
        })
        .collect()
}

fn moved_note(gone: &[&str], new: &[&str]) -> String {
    let moved = moves(gone, new);
    if moved.is_empty() {
        String::new()
    } else {
        format!("\nmoved to another file; rename the key: {moved:?}")
    }
}

#[test]
fn a_site_that_moved_into_a_submodule_is_named_with_its_new_key() {
    assert!(!within_module("morloc-nexus/main.rs", "morloc-nexus/file/tests.rs"));
    assert!(within_module("morloc-runtime/stream/mod.rs", "morloc-runtime/stream/x.rs"));
    assert!(!within_module("morloc-runtime/stream.rs", "morloc-runtime/streams/x.rs"));
    assert!(!within_module("binders/py/pool.py", "binders/r/pool.py"));
    let listed: HashSet<String> = [
        "morloc-runtime/stream.rs::allocate_slot_cas".to_string(),
        "morloc-runtime/a.rs::gone".to_string(),
        "binders/py/pool.py::-::x".to_string(),
        "morloc-runtime/b.rs::f".to_string(),
    ]
    .into();
    let found: HashSet<String> = [
        "morloc-runtime/stream/slot_lock.rs::allocate_slot_cas".to_string(),
        "binders/r/pool.py::-::x".to_string(),
        "morloc-runtime/c.rs::f".to_string(),
    ]
    .into();
    let e = sites_agree(&listed, &found).unwrap_err();
    assert!(
        e.ends_with("rename the key: [\"morloc-runtime/stream.rs::allocate_slot_cas -> morloc-runtime/stream/slot_lock.rs::allocate_slot_cas\"]"),
        "{e}"
    );
}

/// `Err` naming the sites found but not listed and listed but not found.
fn sites_agree(listed: &HashSet<String>, found: &HashSet<String>) -> Result<(), String> {
    let mut new: Vec<&str> = found.difference(listed).map(String::as_str).collect();
    let mut gone: Vec<&str> = listed.difference(found).map(String::as_str).collect();
    new.sort();
    gone.sort();
    if new.is_empty() && gone.is_empty() {
        return Ok(());
    }
    Err(format!("unreviewed: {new:?}; listed but gone: {gone:?}{}", moved_note(&gone, &new)))
}

fn is_ident_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

fn last_ident(s: &str) -> Option<String> {
    let t = s.trim_end();
    let start = t.len() - t.chars().rev().take_while(|c| is_ident_char(*c)).map(char::len_utf8).sum::<usize>();
    let name = &t[start..];
    (!name.is_empty() && !name.starts_with(|c: char| c.is_ascii_digit())).then(|| name.to_string())
}

// The `:` of a Rust `@name Type` declaration: one that is not half of `::`.
fn type_colon(s: &str) -> Option<usize> {
    let b = s.as_bytes();
    (0..b.len()).find(|&i| b[i] == b':' && b.get(i + 1) != Some(&b':') && (i == 0 || b[i - 1] != b':'))
}

fn first_ident(s: &str) -> Option<String> {
    let name: String = s.trim_start().chars().take_while(|c| is_ident_char(*c)).collect();
    (!name.is_empty()).then_some(name)
}

fn item_id(text: &str) -> Option<&str> {
    let prefix = text.bytes().take_while(|b| b.is_ascii_uppercase()).count();
    if prefix == 0 || text.as_bytes().get(prefix) != Some(&b'-') {
        return None;
    }
    let digits = text[prefix + 1..].bytes().take_while(|b| b.is_ascii_digit()).count();
    (digits > 0).then(|| &text[..prefix + 1 + digits])
}

// -- model items --------------------------------------------------------------

struct Item {
    path: PathBuf,
    id: String,
    status: Option<String>,
    checks: Vec<String>,
}

fn model_items() -> Vec<Item> {
    let mut items = Vec::new();
    for path in walk(&model_dir(), &["md"], &["/tla/"]) {
        let text = std::fs::read_to_string(&path).unwrap();
        let mut current: Option<Item> = None;
        for line in text.lines().chain(std::iter::once("### END")) {
            if let Some(head) = line.strip_prefix("### ") {
                items.extend(current.take());
                current = item_id(head).map(|id| Item { path: path.clone(), id: id.to_string(), status: None, checks: Vec::new() });
            } else if let Some(item) = current.as_mut() {
                if let Some(s) = line.strip_prefix("Status: ") {
                    item.status = Some(s.trim().to_string());
                } else if let Some(c) = line.strip_prefix("Checked by: ") {
                    item.checks.extend(c.split(',').map(|t| t.trim().trim_matches('`').to_string()).filter(|t| !t.is_empty()));
                }
            }
        }
    }
    items
}

// -- Rust sources -------------------------------------------------------------

#[derive(Clone, Copy, PartialEq, Debug)]
enum Kind {
    Lock,
    Atomic,
    Cell,
    FieldLock,
    ThreadLocal,
    Template,
}

impl Kind {
    fn of(ty: &str) -> Kind {
        if is_lock(ty) {
            Kind::Lock
        } else if ty.contains("Atomic") {
            Kind::Atomic
        } else {
            Kind::Cell
        }
    }
}

#[derive(Debug, Clone)]
struct Found {
    id: String,
    kind: Kind,
    ty: String,
    init: String,
    test_only: bool,
    reads_pid: bool,
}

struct Call {
    site: String,
    path: String,
    args: String,
    test_only: bool,
}

#[derive(Default)]
struct RustScan {
    found: Vec<Found>,
    static_muts: Vec<String>,
    macro_statics: Vec<String>,
    calls: Vec<Call>,
    fn_names: HashSet<String>,
    prepare_bodies: String,
    pid_reads: Vec<String>,
    type_parts: HashMap<String, Vec<String>>,
    plain_statics: Vec<Found>,
}

fn is_held(ty: &str) -> bool {
    ty.starts_with("Held <") || ty.contains(":: Held <")
}

fn is_reset(ty: &str) -> bool {
    ty.starts_with("Reset <") || ty.contains(":: Reset <")
}

fn interior_mutable(ty: &str) -> bool {
    is_held(ty)
        || is_reset(ty)
        || (!ty.contains("Guard")
        && ["Mutex", "RwLock", "Condvar", "Atomic", "Once", "LazyLock", "Cell", "RefCell", "UnsafeCell"]
            .iter()
            .any(|w| ty.contains(w)))
}

fn is_lock(ty: &str) -> bool {
    is_held(ty) || is_reset(ty) || (!ty.contains("Guard") && !ty.contains("PhantomData") && ["Mutex", "RwLock", "Condvar"].iter().any(|w| ty.contains(w)))
}

fn takes_lock(body: &str, name: &str) -> bool {
    let call = format!("{name}.lock()");
    body.match_indices(&call).any(|(i, _)| {
        !body[..i].chars().next_back().is_some_and(|c| c.is_alphanumeric() || c == '_')
    })
}

#[test]
fn a_lock_name_inside_a_longer_name_is_not_a_take() {
    let body = "crate::stream::REGISTRY_SEGMENT.lock()";
    assert!(takes_lock(body, "REGISTRY_SEGMENT"));
    assert!(!takes_lock(body, "SEGMENT"));
}

fn has_test_attr(attrs: &[syn::Attribute]) -> bool {
    attrs.iter().any(|a| {
        let path = a.path().to_token_stream().to_string();
        let tokens = a.to_token_stream().to_string().replace(' ', "");
        path == "test"
            || (path == "cfg"
                && (tokens.contains("cfg(test)")
                    || tokens.contains("cfg(all(test")
                    || tokens.contains("cfg(any(test,feature=\"test-hooks\"))")
                    || tokens.contains("cfg(any(feature=\"test-hooks\",test))")))
    })
}

/// The `test-hooks` feature of morloc-runtime-types is turned on only by
/// dev-dependencies, so no build of the runtime itself carries the hooks.
#[test]
fn the_test_hooks_feature_is_enabled_only_for_tests() {
    let mut problems = Vec::new();
    for c in CRATES {
        let manifest = crate_dir(c).join("Cargo.toml");
        let text = std::fs::read_to_string(&manifest).unwrap();
        let mut section = String::new();
        for (n, line) in text.lines().enumerate() {
            let t = line.trim();
            if t.starts_with('[') {
                section = t.to_string();
                continue;
            }
            if t.starts_with('#') || !t.contains("test-hooks") {
                continue;
            }
            let defines = *c == "morloc-runtime-types" && section == "[features]" && t.replace(' ', "") == "test-hooks=[]";
            if !(defines || section == "[dev-dependencies]") {
                problems.push(format!("{c}/Cargo.toml:{}: test-hooks in {section}", n + 1));
            }
        }
    }
    let root = std::fs::read_to_string(rust_root().join("Cargo.toml")).unwrap();
    if root.contains("test-hooks") {
        problems.push("Cargo.toml: test-hooks in the workspace manifest".into());
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
}

#[test]
fn a_test_only_cfg_is_found_in_either_order() {
    let attrs: Vec<syn::Attribute> = [
        quote::quote!(#[cfg(any(test, feature = "test-hooks"))]),
        quote::quote!(#[cfg(any(feature = "test-hooks", test))]),
    ]
    .into_iter()
    .map(|t| syn::parse_quote!(#t))
    .collect();
    for a in &attrs {
        assert!(has_test_attr(std::slice::from_ref(a)), "{}", a.to_token_stream());
    }
}

fn reads_pid(text: &str) -> bool {
    let t = text.replace(' ', "");
    t.contains("getpid(") || t.contains("process::id(")
}

struct Scan<'s, 'ast> {
    file: String,
    fns: Vec<(String, &'ast syn::Block)>,
    test_depth: usize,
    out: &'s mut RustScan,
}

impl<'ast> Scan<'_, 'ast> {
    fn scope(&self) -> String {
        self.fns.last().map_or("-".to_string(), |(n, _)| n.clone())
    }

    fn scoped<R>(&mut self, attrs: &[syn::Attribute], f: impl FnOnce(&mut Self) -> R) -> R {
        let t = has_test_attr(attrs) as usize;
        self.test_depth += t;
        let r = f(self);
        self.test_depth -= t;
        r
    }

    fn in_fn(&mut self, name: &syn::Ident, block: &'ast syn::Block, attrs: &[syn::Attribute], f: impl FnOnce(&mut Self)) {
        let name = name.to_string();
        self.out.fn_names.insert(name.clone());
        if PREPARE_HANDLERS.contains(&name.as_str()) {
            self.out.prepare_bodies.push_str(&block.to_token_stream().to_string().replace(' ', ""));
        }
        self.fns.push((name, block));
        self.scoped(attrs, f);
        self.fns.pop();
    }

    fn found(&self, name: &str, kind: Kind, ty: String, init: &str) -> Found {
        let body = self.fns.last().map(|(_, b)| b.to_token_stream().to_string()).unwrap_or_default();
        Found {
            id: format!("{}::{}::{}", self.file, self.scope(), name),
            kind,
            ty,
            init: init.replace(' ', ""),
            test_only: self.test_depth > 0,
            reads_pid: reads_pid(init) || reads_pid(&body),
        }
    }

    fn push(&mut self, name: &str, kind: Kind, ty: String, init: &str) {
        let f = self.found(name, kind, ty, init);
        self.out.found.push(f);
    }

    fn note_pid_read(&mut self) {
        if self.test_depth == 0 {
            let site = format!("{}::{}", self.file, self.scope());
            self.out.pid_reads.push(site);
        }
    }

    /// What a macro's tokens do that the syntax visitor does not see.
    fn note_macro_tokens(&mut self, tokens: &str) {
        if tokens.contains("process :: id") || tokens.contains("getpid") {
            self.note_pid_read();
        }
        for _ in tokens.matches(". pre_exec (") {
            let call = Call { site: format!("{}::{}", self.file, self.scope()), path: ".pre_exec".into(), args: String::new(), test_only: self.test_depth > 0 };
            self.out.calls.push(call);
        }
    }

    fn push_thread_locals(&mut self, tokens: &str) {
        for part in tokens.split("static ").skip(1) {
            if let Some(name) = first_ident(part) {
                self.push(&name, Kind::ThreadLocal, String::new(), part);
            }
        }
    }
}

impl<'ast> Visit<'ast> for Scan<'_, 'ast> {
    fn visit_item_mod(&mut self, m: &'ast syn::ItemMod) {
        self.scoped(&m.attrs, |s| syn::visit::visit_item_mod(s, m));
    }
    fn visit_item_impl(&mut self, i: &'ast syn::ItemImpl) {
        self.scoped(&i.attrs, |s| syn::visit::visit_item_impl(s, i));
    }
    fn visit_item_fn(&mut self, f: &'ast syn::ItemFn) {
        self.in_fn(&f.sig.ident, &f.block, &f.attrs, |s| syn::visit::visit_item_fn(s, f));
    }
    fn visit_impl_item_fn(&mut self, f: &'ast syn::ImplItemFn) {
        self.in_fn(&f.sig.ident, &f.block, &f.attrs, |s| syn::visit::visit_impl_item_fn(s, f));
    }
    fn visit_item_static(&mut self, st: &'ast syn::ItemStatic) {
        let ty = st.ty.to_token_stream().to_string();
        let mutable = matches!(st.mutability, syn::StaticMutability::Mut(_));
        if mutable {
            self.out.static_muts.push(format!("{}::{}::{}", self.file, self.scope(), st.ident));
        }
        let init = st.expr.to_token_stream().to_string();
        if mutable || interior_mutable(&ty) {
            self.scoped(&st.attrs, |s| s.push(&st.ident.to_string(), Kind::of(&ty), ty.clone(), &init));
        } else {
            let f = self.scoped(&st.attrs, |s| s.found(&st.ident.to_string(), Kind::Cell, ty.clone(), &init));
            self.out.plain_statics.push(f);
        }
        syn::visit::visit_item_static(self, st);
    }
    fn visit_item_struct(&mut self, st: &'ast syn::ItemStruct) {
        let parts = st.fields.iter().map(|f| f.ty.to_token_stream().to_string());
        self.out.type_parts.entry(st.ident.to_string()).or_default().extend(parts);
        self.scoped(&st.attrs, |s| {
            for f in &st.fields {
                let ty = f.ty.to_token_stream().to_string();
                if is_lock(&ty) {
                    let field = f.ident.as_ref().map_or("0".to_string(), |i| i.to_string());
                    s.push(&format!("{}.{}", st.ident, field), Kind::FieldLock, ty, "");
                }
            }
        });
    }
    fn visit_item_enum(&mut self, en: &'ast syn::ItemEnum) {
        let parts = en.variants.iter().flat_map(|v| v.fields.iter()).map(|f| f.ty.to_token_stream().to_string());
        self.out.type_parts.entry(en.ident.to_string()).or_default().extend(parts);
        syn::visit::visit_item_enum(self, en);
    }
    fn visit_macro(&mut self, m: &'ast syn::Macro) {
        self.note_macro_tokens(&m.tokens.to_string());
    }
    fn visit_expr_path(&mut self, p: &'ast syn::ExprPath) {
        let names: Vec<String> = p.path.segments.iter().rev().take(2).map(|s| s.ident.to_string()).collect();
        if names.first().is_some_and(|n| n == "getpid") || names == ["id", "process"] {
            self.note_pid_read();
        }
        syn::visit::visit_expr_path(self, p);
    }
    fn visit_item_type(&mut self, t: &'ast syn::ItemType) {
        let ty = t.ty.to_token_stream().to_string();
        self.out.type_parts.entry(t.ident.to_string()).or_default().push(ty);
        syn::visit::visit_item_type(self, t);
    }
    fn visit_item_macro(&mut self, m: &'ast syn::ItemMacro) {
        let path = m.mac.path.to_token_stream().to_string();
        let tokens = m.mac.tokens.to_string();
        self.note_macro_tokens(&tokens);
        if path.ends_with("thread_local") {
            self.scoped(&m.attrs, |s| s.push_thread_locals(&tokens));
        } else if path.ends_with("lazy_static")
            || (path.ends_with("macro_rules") && tokens.split_whitespace().any(|t| t == "static"))
        {
            let name = m.ident.as_ref().map_or("?".to_string(), |i| i.to_string());
            self.out.macro_statics.push(format!("{}::{}", self.file, name));
        }
    }
    fn visit_stmt_macro(&mut self, m: &'ast syn::StmtMacro) {
        let tokens = m.mac.tokens.to_string();
        self.note_macro_tokens(&tokens);
        if m.mac.path.to_token_stream().to_string().ends_with("thread_local") {
            self.push_thread_locals(&tokens);
        }
    }
    fn visit_expr_call(&mut self, c: &'ast syn::ExprCall) {
        if let syn::Expr::Path(p) = &*c.func {
            let call = Call {
                site: format!("{}::{}", self.file, self.scope()),
                path: p.path.to_token_stream().to_string().replace(' ', ""),
                args: c.args.to_token_stream().to_string(),
                test_only: self.test_depth > 0,
            };
            self.out.calls.push(call);
        }
        syn::visit::visit_expr_call(self, c);
    }
    fn visit_expr_method_call(&mut self, m: &'ast syn::ExprMethodCall) {
        self.out.calls.push(Call {
            site: format!("{}::{}", self.file, self.scope()),
            path: format!(".{}", m.method),
            args: m.args.to_token_stream().to_string(),
            test_only: self.test_depth > 0,
        });
        syn::visit::visit_expr_method_call(self, m);
    }
}

/// The module paths of the test-only modules declared in `items`, which
/// belong to module `prefix`.
fn test_only_modules(items: &[syn::Item], prefix: &str, out: &mut HashSet<String>) {
    for i in items {
        if let syn::Item::Mod(m) = i {
            let path = if prefix.is_empty() { m.ident.to_string() } else { format!("{prefix}::{}", m.ident) };
            if has_test_attr(&m.attrs) {
                out.insert(path.clone());
            }
            if let Some((_, inner)) = &m.content {
                test_only_modules(inner, &path, out);
            }
        }
    }
}

fn under_test_module(module: &str, tests: &HashSet<String>) -> bool {
    let segs: Vec<&str> = module.split("::").filter(|s| !s.is_empty()).collect();
    (1..=segs.len()).any(|n| tests.contains(&segs[..n].join("::")))
}

#[test]
fn a_file_below_a_test_only_module_is_test_only() {
    let file: syn::File = syn::parse_str("#[cfg(test)]\nmod tests;\nmod inner { #[cfg(test)] mod deep; }\nmod plain;").unwrap();
    let mut tests = HashSet::new();
    test_only_modules(&file.items, "file", &mut tests);
    assert_eq!(tests, HashSet::from(["file::tests".to_string(), "file::inner::deep".to_string()]));
    assert_eq!(module_path(Path::new("file/tests.rs")), "file::tests");
    assert_eq!(module_path(Path::new("stream/mod.rs")), "stream");
    assert_eq!(module_path(Path::new("lib.rs")), "");
    assert!(under_test_module("file::tests", &tests));
    assert!(under_test_module("file::inner::deep::more", &tests));
    assert!(!under_test_module("tests", &tests));
    assert!(!under_test_module("file::plain", &tests));
    assert!(!under_test_module("", &tests));
}

fn idents(ty: &str) -> Vec<&str> {
    ty.split(|c: char| !is_ident_char(c)).filter(|w| !w.is_empty()).collect()
}

fn interior_types(parts: &HashMap<String, Vec<String>>) -> HashSet<String> {
    let named: Vec<(&String, bool, Vec<&str>)> = parts
        .iter()
        .map(|(n, fs)| (n, fs.iter().any(|f| interior_mutable(f)), fs.iter().flat_map(|f| idents(f)).collect()))
        .collect();
    let mut interior: HashSet<String> = HashSet::new();
    loop {
        let more: Vec<String> = named
            .iter()
            .filter(|(n, own, used)| !interior.contains(*n) && (*own || used.iter().any(|i| interior.contains(*i))))
            .map(|(n, _, _)| n.to_string())
            .collect();
        if more.is_empty() {
            return interior;
        }
        interior.extend(more);
    }
}

#[test]
fn a_static_of_a_type_that_nests_a_lock_is_found() {
    let parts: HashMap<String, Vec<String>> = [
        ("Inner".to_string(), vec!["std :: sync :: atomic :: AtomicUsize".to_string()]),
        ("Outer".to_string(), vec!["Option < Inner >".to_string()]),
        ("Table".to_string(), vec!["[Outer ; 4]".to_string()]),
        ("Plain".to_string(), vec!["u32".to_string()]),
    ]
    .into_iter()
    .collect();
    let interior = interior_types(&parts);
    assert!(["Inner", "Outer", "Table"].iter().all(|n| interior.contains(*n)));
    assert!(!interior.contains("Plain"));
}

fn scan_rust() -> &'static RustScan {
    static SCAN: std::sync::OnceLock<RustScan> = std::sync::OnceLock::new();
    SCAN.get_or_init(scan_rust_sources)
}

/// Scan the sources of `krate`, given as (path below `src`, text).
fn scan_crate(krate: &str, files: &[(PathBuf, String)], out: &mut RustScan) {
    let parsed: Vec<(&PathBuf, String, syn::File)> = files
        .iter()
        .map(|(rel, text)| {
            let file = syn::parse_file(text).unwrap_or_else(|e| panic!("{krate}/{}: {e}", rel.display()));
            (rel, module_path(rel), file)
        })
        .collect();
    let mut test_mods = HashSet::new();
    for (_, module, file) in &parsed {
        test_only_modules(&file.items, module, &mut test_mods);
    }
    for (rel, module, file) in &parsed {
        let mut scan = Scan {
            file: format!("{krate}/{}", rel.to_string_lossy()),
            fns: Vec::new(),
            test_depth: under_test_module(module, &test_mods) as usize,
            out: &mut *out,
        };
        scan.visit_file(file);
    }
}

fn scan_rust_sources() -> RustScan {
    let mut out = RustScan::default();
    for krate in CRATES {
        let src = crate_dir(krate).join("src");
        let files: Vec<(PathBuf, String)> = walk(&src, &["rs"], &[])
            .into_iter()
            .map(|f| (f.strip_prefix(&src).unwrap().to_path_buf(), std::fs::read_to_string(&f).unwrap()))
            .collect();
        scan_crate(krate, &files, &mut out);
    }
    let interior = interior_types(&out.type_parts);
    let plain = std::mem::take(&mut out.plain_statics);
    for f in plain {
        if idents(&f.ty).iter().any(|i| interior.contains(*i)) {
            out.found.push(f);
        }
    }
    out
}

// -- binder sources and code templates ----------------------------------------

fn other_found(file: &Path, scope: &str, name: String, kind: Kind) -> Found {
    Found {
        id: format!("{}::{}::{}", file.strip_prefix(repo_root()).unwrap().display(), scope, name),
        kind,
        ty: String::new(),
        init: String::new(),
        test_only: false,
        reads_pid: false,
    }
}

fn scan_c(out: &mut Vec<Found>) {
    for f in walk(&repo_root().join("binders"), &["c", "cpp", "hpp", "h"], &["nanoarrow"]) {
        for (scope, name, kind) in scan_c_text(&std::fs::read_to_string(&f).unwrap()) {
            out.push(other_found(&f, &scope, name, kind));
        }
    }
}

/// The process-wide values a C or C++ source declares, as (scope, name, kind).
fn scan_c_text(text: &str) -> Vec<(String, String, Kind)> {
    let locks = ["std::mutex", "std::once_flag", "pthread_mutex_t", "pthread_once_t", "std::condition_variable"];
    let mut out = Vec::new();
    let mut scope = "-".to_string();
    for line in text.lines() {
        let at_col0 = !line.starts_with(char::is_whitespace);
        let trimmed = line.trim();
        let comment = trimmed.starts_with("//") || trimmed.starts_with("/*") || trimmed.starts_with('*');
        if at_col0 && line.contains('(') && !trimmed.ends_with(';') && !trimmed.starts_with('#') && !comment {
            if let Some(name) = last_ident(line.split('(').next().unwrap()) {
                scope = name;
            }
        }
        if at_col0 && trimmed == "}" {
            scope = "-".to_string();
        }
        let mut lock_found = false;
        for lock in locks {
            if let Some(name) = trimmed.split(lock).nth(1).and_then(first_ident) {
                out.push((scope.clone(), name, Kind::Lock));
                lock_found = true;
            }
        }
        let starts = |ks: &[&str]| ks.iter().any(|k| trimmed.starts_with(k));
        let keyword = starts(&["static ", "thread_local ", "__thread "]);
        let constant = starts(&["static const ", "static constexpr ", "static inline "]);
        let namespace_scope = at_col0
            && scope == "-"
            && trimmed.ends_with(';')
            && !lock_found
            && !starts(&[
                "#", "//", "/*", "}", "using ", "typedef ", "extern ", "template ", "template<", "const ", "constexpr ",
                "inline const ", "inline constexpr ",
                "namespace ", "friend ", "return ", "concept ",
            ]);
        let head = trimmed.split(['=', ';', '[', '{']).next().unwrap();
        let name = match head.find('(') {
            Some(at) if head[at..].starts_with("(*") => first_ident(&head[at + 2..]).filter(|_| head[at + 2..].contains(')')),
            Some(_) => None,
            None => {
                let tagged = ["struct", "class", "enum", "union"].contains(&head.split_whitespace().next().unwrap_or(""));
                let words = head.split_whitespace().count();
                last_ident(head).filter(|_| if tagged { words >= 3 && type_colon(head).is_none() } else { words >= 2 })
            }
        };
        if let Some(name) = name.filter(|_| (keyword && !constant) || (!keyword && namespace_scope)) {
            let local = if at_col0 { "-".to_string() } else { scope.clone() };
            let per_thread = trimmed.contains("__thread") || trimmed.contains("thread_local");
            out.push((local, name, if per_thread { Kind::ThreadLocal } else { Kind::Cell }));
        }
    }
    out
}

#[test]
fn the_c_scan_finds_namespace_scope_globals() {
    let fixture = "\
#include <atomic>
namespace mlc {
std::atomic<uint64_t> plain_count{0};
int plain_int = 3;
static std::atomic<const ops*> braced_{nullptr};
void (*probe_fn)() = nullptr;
static void (*static_probe)(int);
using alias_t = int;
typedef int other_t;
extern int declared_elsewhere;
const int fixed = 1;
constexpr int also_fixed = 2;
inline constexpr int inline_fixed = 4;
inline int inline_global = 5;
template <typename T> T fn_template(T);
int a_prototype(int x);
bool takes_a_callback(void (*callback)(void*), void* p);
struct forward_decl;
struct stat tagged_global;
enum class opaque_enum : int;
class derived_decl;
static const int fork_hook_ = register_hook(nullptr, [] { plain_count++; });
// a comment at column 0 that mentions a call (like this)
int after_comment = 0;
/* a block comment (with parentheses) */
int after_block_comment = 0;
template <class T>
concept a_concept = requires(T t) { t.f(); };
int a_function(int x) {
    static int local_count = 0;
    int not_global = 1;
    return x + not_global + local_count;
}
}
";
    let mut found: Vec<(String, String)> = scan_c_text(fixture).into_iter().map(|(s, n, _)| (s, n)).collect();
    found.sort();
    let mut want: Vec<(String, String)> = [
        ("-", "after_block_comment"),
        ("-", "after_comment"),
        ("-", "braced_"),
        ("-", "inline_global"),
        ("-", "plain_count"),
        ("-", "plain_int"),
        ("-", "probe_fn"),
        ("-", "tagged_global"),
        ("-", "static_probe"),
        ("a_function", "local_count"),
    ]
    .iter()
    .map(|(s, n)| (s.to_string(), n.to_string()))
    .collect();
    want.sort();
    assert_eq!(found, want);
}

fn scan_py(out: &mut Vec<Found>) {
    let ctors = [
        "threading.Lock(", "threading.RLock(", "threading.Condition(", "threading.Event(",
        "threading.Semaphore(", "threading.BoundedSemaphore(", "queue.Queue(", "queue.SimpleQueue(",
    ];
    for f in walk(&repo_root().join("binders"), &["py"], &[]) {
        for line in std::fs::read_to_string(&f).unwrap().lines() {
            if let Some((lhs, rhs)) = line.split_once('=') {
                if ctors.iter().any(|k| rhs.trim_start().starts_with(k)) {
                    out.push(other_found(&f, "-", lhs.trim().to_string(), Kind::Lock));
                }
            }
        }
    }
}

fn scan_templates(out: &mut Vec<Found>) {
    for f in walk(&repo_root().join("library"), &["hs"], &[]) {
        for line in std::fs::read_to_string(&f).unwrap().lines() {
            let t = line.trim_start();
            if t.starts_with("--") {
                continue;
            }
            for part in t.split('"').skip(1).step_by(2) {
                for (at, _) in part.match_indices("static ") {
                    let before = part[..at].trim_end();
                    if !(before.is_empty() || before.ends_with('{') || before.ends_with(';')) {
                        continue;
                    }
                    let rest = &part[at + "static ".len()..];
                    let end = rest.find(['=', ';', '(']).unwrap_or(rest.len());
                    if rest[end..].starts_with('(') {
                        continue;
                    }
                    let head = &rest[..end];
                    let name = match type_colon(head) {
                        Some(at) => last_ident(&head[..at]),
                        None => last_ident(head),
                    };
                    if let Some(name) = name {
                        out.push(other_found(&f, "-", name, Kind::Template));
                    }
                }
            }
        }
    }
}

fn all_found(scan: &RustScan) -> Vec<Found> {
    let mut found = scan.found.clone();
    scan_c(&mut found);
    scan_py(&mut found);
    scan_templates(&mut found);
    found
}

// -- the state registry -------------------------------------------------------

struct Row {
    id: String,
    class: String,
    rank: Option<u32>,
    cites: Vec<String>,
}

fn table_after(heading: &str) -> Vec<Vec<String>> {
    let text = std::fs::read_to_string(model_dir().join("state.md")).unwrap();
    let Some(start) = text.find(heading) else { return Vec::new() };
    text[start..]
        .lines()
        .skip(1)
        .skip_while(|l| !l.starts_with('|'))
        .take_while(|l| l.starts_with('|'))
        .skip(2)
        .map(|l| l.trim_matches('|').split('|').map(|c| c.trim().to_string()).collect())
        .collect()
}

const REGISTRY_HEADER: &str = "id\tclass\trank\tcites";

fn parse_registry(text: &str) -> Result<Vec<Row>, String> {
    let mut lines = text.lines().enumerate();
    match lines.next() {
        Some((_, REGISTRY_HEADER)) => {}
        other => return Err(format!("line 1: expected header {REGISTRY_HEADER:?}, found {:?}", other.map(|(_, l)| l))),
    }
    lines
        .map(|(i, line)| {
            let at = i + 1;
            let c: Vec<&str> = line.split('\t').collect();
            let [id, class, rank, cites] = c[..] else {
                return Err(format!("line {at}: expected 4 tab-separated fields, found {}", c.len()));
            };
            if id.is_empty() || class.is_empty() {
                return Err(format!("line {at}: id and class are required"));
            }
            let rank = if rank.is_empty() {
                None
            } else {
                Some(rank.parse().map_err(|_| format!("line {at}: rank {rank:?} is not a number"))?)
            };
            Ok(Row {
                id: id.to_string(),
                class: class.to_string(),
                rank,
                cites: cites.split(',').map(|s| s.trim().to_string()).filter(|s| !s.is_empty()).collect(),
            })
        })
        .collect()
}

fn rows() -> Vec<Row> {
    let text = std::fs::read_to_string(model_dir().join("registry.tsv")).unwrap();
    parse_registry(&text).unwrap_or_else(|e| panic!("model/runtime/registry.tsv: {e}"))
}

#[test]
fn the_registry_parser_rejects_malformed_rows() {
    let ok = format!("{REGISTRY_HEADER}\na::-::X\theld\t3\tFORK-5, FORK-10\nb::-::Y\tcounter\t\t\n");
    let rows = parse_registry(&ok).unwrap();
    assert_eq!((rows[0].rank, rows[0].cites.len(), rows[1].rank), (Some(3), 2, None));
    for bad in [
        "id class rank cites\na\theld\t\t\n".to_string(),
        format!("{REGISTRY_HEADER}\na\theld\t\n"),
        format!("{REGISTRY_HEADER}\na\theld\tx\t\n"),
        format!("{REGISTRY_HEADER}\n\theld\t\t\n"),
        format!("{REGISTRY_HEADER}\n\n"),
    ] {
        assert!(parse_registry(&bad).is_err(), "accepted {bad:?}");
    }
}

// FORK-6: `site` is `crate/file.rs::function`; true if that function's body contains `needle`.
fn site_body_calls(site: &str, needle: &str) -> bool {
    let Some((file, func)) = site.split_once("::") else { return false };
    let Some((krate, rel)) = file.split_once('/') else { return false };
    let path = crate_dir(krate).join("src").join(rel);
    let Ok(text) = std::fs::read_to_string(path) else { return false };
    let Some(start) = text.find(&format!("fn {func}(")) else { return false };
    let body = &text[start..];
    let end = body[1..].find("\nfn ").or_else(|| body[1..].find("\npub ")).map_or(body.len(), |e| e + 1);
    body[..end].contains(needle)
}

fn fork_sites() -> Vec<(String, String)> {
    table_after("## Fork sites").into_iter().map(|c| (c[0].clone(), c[1].clone())).collect()
}

/// Functions outside tests that fork through std's `Command::pre_exec`, whose
/// closure runs in the child before exec.
fn pre_exec_sites(scan: &RustScan) -> HashSet<String> {
    scan.calls
        .iter()
        .filter(|c| !c.test_only && (c.path == ".pre_exec" || c.path.ends_with("::pre_exec")))
        .filter(|c| ["morloc-nexus/", "morloc-runtime/"].iter().any(|k| c.site.starts_with(k)))
        .map(|c| c.site.clone())
        .collect()
}

#[test]
fn a_pre_exec_after_an_out_of_line_test_module_is_found() {
    let main = "#[cfg(test)]\nmod panic_tests;\n\
        fn main() { let mut c = Command::new(\"x\"); unsafe { c.pre_exec(|| Ok(())) }; }\n\
        #[cfg(test)]\nmod t { fn g(c: &mut Command) { unsafe { c.pre_exec(|| Ok(())) }; } }\n";
    let tests = "fn h(c: &mut Command) { unsafe { c.pre_exec(|| Ok(())) }; }\n";
    let macros = "macro_rules! child { ($c:expr) => { unsafe { $c.pre_exec(|| Ok(())) } }; }\n\
        fn spawn(c: &mut Command) { run!(unsafe { c.pre_exec(|| Ok(())) }); }\n\
        fn wrapped(c: &mut Command) -> u8 { let n = f(vec![c.pre_exec(|| Ok(()))]); n }\n\
        fn by_path(c: &mut Command) { unsafe { CommandExt::pre_exec(c, || Ok(())) }; }\n";
    let mut scan = RustScan::default();
    let files = [
        (PathBuf::from("main.rs"), main.to_string()),
        (PathBuf::from("panic_tests.rs"), tests.to_string()),
        (PathBuf::from("spawn.rs"), macros.to_string()),
    ];
    scan_crate("morloc-nexus", &files, &mut scan);
    let want = ["morloc-nexus/main.rs::main", "morloc-nexus/spawn.rs::-", "morloc-nexus/spawn.rs::spawn", "morloc-nexus/spawn.rs::wrapped", "morloc-nexus/spawn.rs::by_path"];
    assert_eq!(pre_exec_sites(&scan), want.iter().map(|s| s.to_string()).collect::<HashSet<_>>());
}

fn production_calls<'a>(scan: &'a RustScan, path: &'a str) -> impl Iterator<Item = &'a Call> {
    scan.calls.iter().filter(move |c| !c.test_only && c.path == path)
}

// -- rules --------------------------------------------------------------------

#[test]
fn no_crate_declares_a_static_mut() {
    let scan = scan_rust();
    assert!(scan.static_muts.is_empty(), "static mut declared at:\n{}", scan.static_muts.join("\n"));
}

#[test]
fn every_descriptor_is_created_close_on_exec() {
    let raw = ["pipe", "socket", "socketpair", "accept", "dup", "mkstemp", "fopen", "popen"];
    let scan = scan_rust();
    let mut found = Vec::new();
    let fd: Vec<String> = module_files("morloc-runtime-types", "fd")
        .iter()
        .map(|f| format!("morloc-runtime-types/{}::", f.strip_prefix(crate_dir("morloc-runtime-types").join("src")).unwrap().display()))
        .collect();
    for c in scan.calls.iter().filter(|c| !fd.iter().any(|f| c.site.starts_with(f.as_str()))) {
        let Some(f) = c.path.strip_prefix("libc::") else { continue };
        if raw.contains(&f) {
            found.push(format!("{}: libc::{f}", c.site));
        } else if (f == "open" || f == "openat") && !c.args.contains("O_CLOEXEC") {
            found.push(format!("{}: libc::{f} without O_CLOEXEC", c.site));
        }
    }
    assert!(found.is_empty(), "descriptors not created close-on-exec:\n{}", found.join("\n"));
}

/// NET-11: each raw read and why it cannot discard bytes that follow what
/// it reads. A new read fails until it is reviewed and listed here.
const NET_11_READ_SITES: &[(&str, &str)] = &[
    ("morloc-nexus/stdio_server.rs::read_fill_fd libc::read", "fills exactly the buffer asked"),
    ("morloc-runtime-types/net_limits.rs::recv_flags_by libc::recv", "callers bound it to the bytes still owed"),
    ("morloc-runtime-types/net_limits.rs::refuse_busy libc::recv", "drains a connection that then closes"),
    ("morloc-runtime/daemon_ffi/eval.rs::drain_pair libc::read", "drains a wake pipe"),
    ("morloc-runtime/daemon_ffi/connection.rs::handle_lp_connection libc::recv", "one-byte peek"),
    ("morloc-runtime/daemon_ffi/wire.rs::recv_exact libc::recv", "reads exactly the length owed"),
    ("morloc-runtime/fork_policy.rs::morloc_fork_worker libc::read", "one gate byte"),
    ("morloc-runtime/fork_pool.rs::peek libc::recv", "one-byte peek"),
    ("morloc-runtime/fork_pool.rs::read_retired libc::read", "whole 4-byte tokens, checked"),
    ("morloc-runtime/fork_pool.rs::run libc::read", "drains a wake pipe"),
    ("morloc-runtime/ipc_ffi.rs::recv libc::recv", "the frame reader: reports a read past the packet"),
    ("morloc-runtime/ipc_ffi.rs::try_answer_ping libc::recv", "peeks a header, then reads exactly it"),
    ("morloc-runtime/lifeline.rs::wait_for_end libc::read", "reads to end of file"),
    ("morloc-nexus/cli.rs::resolve_manifest_target .read", "a file's first bytes, to classify it"),
    ("morloc-nexus/file.rs::read_at_most .read", "a file's first bytes, to classify it"),
    ("morloc-nexus/mcp.rs::read .read", "the deadline reader under one BufReader per connection"),
    ("morloc-nexus/mcp.rs::serve BufReader::new", "one BufReader over stdin for the server's life"),
    ("morloc-nexus/mcp.rs::serve_conn BufReader::new", "one BufReader per connection, for its life"),
    ("morloc-nexus/process.rs::wait_for_daemon .read", "reads exactly the reply's length"),
    ("morloc-nexus/view.rs::drain_stdin_to_temp_with_prefix .read", "copies every byte to a file"),
    ("morloc-nexus/view.rs::handle_stdin_input .read", "a prefix that is handed on with the rest"),
    ("morloc-nexus/view.rs::read_exact_or_eof .read", "fills exactly the buffer asked"),
    ("morloc-runtime-types/compression.rs::decompress_payload_zstd_into .read", "an in-memory decoder"),
    ("morloc-runtime/cli.rs::spool_to_temp .read", "copies every byte to a file"),
    ("morloc-runtime/slurm_bridge.rs::rpc BufReader::new", "one request per connection"),
    ("morloc-runtime/stream/open.rs::read_schema_from_file .read", "a file's first bytes; the file is opened again to read it"),
    ("morloc-runtime/pool_ffi.rs::serve libc::read", "drains a wake pipe"),
    ("morloc-runtime/cpus.rs::read_small_file .read", "a small proc or sysfs file, read whole"),
];

#[test]
fn every_raw_read_is_reviewed_against_its_framing() {
    let raw = ["recv", "recvfrom", "recvmsg", "read"];
    let partial = [".read", "BufReader::new", "std::io::BufReader::new"];
    let scan = scan_rust();
    let reads: HashSet<String> = scan
        .calls
        .iter()
        .filter(|c| !c.test_only)
        .filter(|c| {
            c.path.strip_prefix("libc::").is_some_and(|f| raw.contains(&f))
                || (partial.contains(&c.path.as_str()) && !matches!(c.args.trim(), "" | "true"))
        })
        .map(|c| format!("{} {}", c.site, c.path))
        .collect();
    let listed: HashSet<String> = NET_11_READ_SITES.iter().map(|(s, _)| s.to_string()).collect();
    if let Err(e) = sites_agree(&listed, &reads) {
        panic!("NET-11: a reader never discards a byte that follows what it reads. {e}");
    }
}

/// The `#[test]` functions of every crate's integration tests (`tests/`).
fn integration_test_names() -> HashSet<String> {
    let mut names = HashSet::new();
    for krate in CRATES {
        let dir = crate_dir(krate).join("tests");
        if !dir.is_dir() {
            continue;
        }
        for f in walk(&dir, &["rs"], &[]) {
            let text = std::fs::read_to_string(&f).unwrap();
            let file = syn::parse_file(&text).unwrap_or_else(|e| panic!("{}: {e}", f.display()));
            collect_tests(&file.items, &mut names);
        }
    }
    names
}

fn collect_tests(items: &[syn::Item], names: &mut HashSet<String>) {
    for item in items {
        match item {
            syn::Item::Fn(func) if func.attrs.iter().any(|a| a.path().is_ident("test")) => {
                names.insert(func.sig.ident.to_string());
            }
            syn::Item::Mod(m) => {
                if let Some((_, inner)) = &m.content {
                    collect_tests(inner, names);
                }
            }
            _ => {}
        }
    }
}

#[test]
fn model_items_are_checked() {
    let scan = scan_rust();
    let integration = integration_test_names();
    let standalone = model_dir().join("../../test-suite/integration/suites/standalone/run-tests.sh");
    let standalone = std::fs::read_to_string(standalone).unwrap();
    let rust_cache = model_dir().join("../../test-suite/integration/suites/rust-cache/run-tests.sh");
    let rust_cache = std::fs::read_to_string(rust_cache).unwrap();
    let items = model_items();
    let golden_tests = golden_test_names(&repo_root().join("test-suite/golden"));
    let mut problems = Vec::new();
    let mut ids: HashMap<&str, &Path> = HashMap::new();
    for item in &items {
        let at = item.path.display();
        if let Some(prev) = ids.insert(&item.id, &item.path) {
            problems.push(format!("{} defined in {} and {at}", item.id, prev.display()));
        }
        match item.status.as_deref() {
            Some("implemented") => {
                if item.checks.is_empty() {
                    problems.push(format!("{} ({at}) is implemented but names no test", item.id));
                }
                for check in &item.checks {
                    let exists = if let Some(dir) = check.strip_prefix("golden:") {
                        golden_tests.contains(dir)
                    } else if let Some(cfg) = check.strip_prefix("tla:") {
                        model_dir().join("tla").join(format!("{cfg}.cfg")).exists()
                    } else if let Some(case) = check.strip_prefix("standalone:") {
                        standalone.contains(&format!("check {case} ")) || standalone.contains(&format!("bad \"{case}:"))
                    } else if let Some(case) = check.strip_prefix("rust-cache:") {
                        rust_cache.contains(&format!("expect {case} "))
                    } else {
                        scan.fn_names.contains(check) || integration.contains(check)
                    };
                    if !exists {
                        problems.push(format!("{} ({at}) names {check}, which does not exist", item.id));
                    }
                }
            }
            Some("deviation") | Some("draft") | Some("retired") => {
                if !item.checks.is_empty() {
                    problems.push(format!("{} ({at}) is not implemented but names tests", item.id));
                }
            }
            other => problems.push(format!("{} ({at}) has status {other:?}", item.id)),
        }
    }
    for file in rust_sources() {
        let text = std::fs::read_to_string(&file).unwrap();
        for (i, line) in text.lines().enumerate() {
            let Some(comment) = line.trim_start().strip_prefix("// ") else { continue };
            let comment = comment.strip_prefix("SAFETY: ").unwrap_or(comment);
            if let Some(id) = item_id(comment) {
                if comment[id.len()..].starts_with(':') && !ids.contains_key(id) {
                    problems.push(format!("{}:{} cites {id}, which no model item defines", file.display(), i + 1));
                }
            }
        }
    }
    assert!(items.len() >= 20, "found only {} model items", items.len());
    assert!(problems.is_empty(), "model problems:\n{}", problems.join("\n"));
}

#[test]
fn every_process_wide_value_is_registered() {
    let rows = rows();
    let ids: HashSet<&str> = rows.iter().map(|r| r.id.as_str()).collect();
    let missing: Vec<String> = all_found(&scan_rust())
        .into_iter()
        .filter(|f| !ids.contains(f.id.as_str()))
        .map(|f| format!("{}\t?\t\t   ({:?}{})", f.id, f.kind, if f.test_only { ", test-only" } else { "" }))
        .collect();
    assert!(missing.is_empty(), "process-wide values missing from model/runtime/registry.tsv:\n{}", missing.join("\n"));
}

#[test]
fn every_registry_row_names_a_value_in_code() {
    let found: HashSet<String> = all_found(&scan_rust()).into_iter().map(|f| f.id).collect();
    let ids: HashSet<String> = rows().into_iter().map(|r| r.id).collect();
    let mut stale: Vec<&str> = ids.difference(&found).map(String::as_str).collect();
    let unregistered: Vec<&str> = found.difference(&ids).map(String::as_str).collect();
    stale.sort();
    assert!(
        stale.is_empty(),
        "model/runtime/registry.tsv rows with no value in code:\n{}{}",
        stale.join("\n"),
        moved_note(&stale, &unregistered)
    );
}

#[test]
fn registry_rows_obey_their_class() {
    let scan = scan_rust();
    let found: HashMap<String, Found> = all_found(&scan).into_iter().map(|f| (f.id.clone(), f)).collect();
    let deviations: HashSet<String> =
        model_items().into_iter().filter(|i| i.status.as_deref() == Some("deviation")).map(|i| i.id).collect();
    let mut problems = Vec::new();
    let mut ranks = HashMap::new();
    for r in rows() {
        if !CLASSES.contains(&r.class.as_str()) {
            problems.push(format!("{}: unknown class {}", r.id, r.class));
        }
        for c in r.cites.iter().filter(|c| !deviations.contains(*c)) {
            problems.push(format!("{}: cites {c}, which is not a deviation item", r.id));
        }
        if (r.class == "held") != r.rank.is_some() {
            problems.push(format!("{}: a rank is given exactly for held rows", r.id));
        }
        if let Some(other) = r.rank.and_then(|rank| ranks.insert(rank, r.id.clone())) {
            problems.push(format!("{}: rank also used by {other}", r.id));
        }
        let Some(f) = found.get(&r.id) else { continue };
        if (r.class == "test-only") != f.test_only {
            problems.push(format!("{}: class {} but test-only in code is {}", r.id, r.class, f.test_only));
        }
        if f.kind == Kind::Cell && f.reads_pid && !["fork-scoped", "exec-only", "test-only"].contains(&r.class.as_str()) {
            problems.push(format!("{}: caches a value derived from the process id but is {}", r.id, r.class));
        }
        if r.class != "held" && is_held(&f.ty) {
            problems.push(format!("{}: declared Held but its class is {}", r.id, r.class));
        }
        if !["reset", "test-only"].contains(&r.class.as_str()) && is_reset(&f.ty) {
            problems.push(format!("{}: declared Reset but its class is {}", r.id, r.class));
        }
        if r.class == "reset" && !r.cites.iter().any(|c| c == "FORK-8") && !is_reset(&f.ty) {
            problems.push(format!("{}: reset but not declared Reset", r.id));
        }
        if r.class == "held" && !r.cites.iter().any(|c| c == "FORK-5") {
            let name = r.id.rsplit("::").next().unwrap();
            if !is_held(&f.ty) {
                problems.push(format!("{}: held but not declared Held", r.id));
            } else if !f
                .init
                .trim_start_matches("crate::fork_policy::")
                .starts_with(&format!("Held::new({},", r.rank.unwrap()))
            {
                problems.push(format!("{}: its Held rank differs from the registry's {}", r.id, r.rank.unwrap()));
            }
            if !takes_lock(&scan.prepare_bodies, name) {
                problems.push(format!("{}: held but no prepare handler takes it", r.id));
            }
        }
    }
    for m in &scan.macro_statics {
        problems.push(format!("{m}: a macro declares a static, which the registry cannot see"));
    }
    let sites = fork_sites();
    let listed: HashSet<&str> = sites.iter().map(|(s, _)| s.as_str()).collect();
    let pre_exec = pre_exec_sites(&scan);
    let forking: HashSet<&str> = production_calls(&scan, "libc::fork")
        .map(|c| c.site.as_str())
        .chain(pre_exec.iter().map(String::as_str))
        .collect();
    let unlisted: Vec<&str> = forking.difference(&listed).copied().collect();
    let not_forking: Vec<&str> = listed.difference(&forking).copied().collect();
    for site in &unlisted {
        problems.push(format!("{site}: forks but is not in the fork sites table"));
    }
    if let Some(note) = Some(moved_note(&not_forking, &unlisted)).filter(|n| !n.is_empty()) {
        problems.push(format!("model/runtime/state.md ## Fork sites:{note}"));
    }
    for (site, child) in &sites {
        if !["exec", "signal-safe", "worker"].contains(&child.as_str()) {
            problems.push(format!("{site}: unknown child kind {child}"));
        }
        if child == "worker" && !site_body_calls(site, "thread_count()") {
            problems.push(format!("{site}: forks a worker without counting its threads (FORK-6)"));
        }
        if !forking.contains(site.as_str()) {
            problems.push(format!("{site}: listed as a fork site but does not fork"));
        }
    }
    assert!(problems.is_empty(), "model/runtime/registry.tsv disagrees with the code:\n{}", problems.join("\n"));
}

#[test]
fn deviating_rows_only_decrease() {
    let deviating = rows().iter().filter(|r| !r.cites.is_empty()).count();
    assert!(deviating <= MAX_DEVIATING_ROWS, "{deviating} rows cite deviations; the limit is {MAX_DEVIATING_ROWS}");
    let scan = scan_rust();
    let env_reads = scan
        .calls
        .iter()
        .filter(|c| !c.test_only && (c.path.ends_with("env::var") || c.path.ends_with("env::var_os")))
        .count();
    assert!(env_reads <= MAX_ENV_READS, "{env_reads} environment reads outside tests; the limit is {MAX_ENV_READS}");
}

/// The functions in `text` that load a slot's generation more than once,
/// directly or through `current_gen`.
fn generation_rereads(text: &str) -> Vec<String> {
    fn loads(body: &str) -> usize {
        ["generation . load", "current_gen ("]
            .iter()
            .map(|p| body.matches(p).count())
            .sum()
    }
    struct Loads(Vec<String>);
    impl<'ast> Visit<'ast> for Loads {
        fn visit_item_fn(&mut self, f: &'ast syn::ItemFn) {
            if loads(&f.block.to_token_stream().to_string()) > 1 {
                self.0.push(f.sig.ident.to_string());
            }
            syn::visit::visit_item_fn(self, f);
        }
        fn visit_impl_item_fn(&mut self, f: &'ast syn::ImplItemFn) {
            if loads(&f.block.to_token_stream().to_string()) > 1 {
                self.0.push(f.sig.ident.to_string());
            }
            syn::visit::visit_impl_item_fn(self, f);
        }
    }
    let mut loads = Loads(Vec::new());
    loads.visit_file(&syn::parse_file(text).unwrap());
    loads.0
}

#[test]
fn a_rule_over_a_module_reads_its_submodules() {
    let src = crate_dir("morloc-runtime").join("src");
    let stream = module_files("morloc-runtime", "stream");
    for f in ["stream.rs", "stream/slot_lock.rs", "stream/channel.rs"] {
        assert!(stream.contains(&src.join(f)), "module_files(stream) misses {f}: {stream:?}");
    }
    let scan = scan_rust();
    assert!(scan.calls.iter().any(|c| c.site.starts_with("morloc-runtime/stream/slot_lock.rs::")));
    let nested: Vec<&Call> = scan.calls.iter().filter(|c| c.site.starts_with("morloc-nexus/file/tests.rs::")).collect();
    assert!(!nested.is_empty() && nested.iter().all(|c| c.test_only), "file/tests.rs is a test-only module");
    let text = "impl S { fn f(&self) { self.generation.load(A); g(self.generation.load(B)); } }\nfn h(s: &S) { s.generation.load(A); }";
    assert_eq!(generation_rereads(text), ["f"]);
    let text = "fn f(s: &S) { let g = current_gen(s); copy(s); if current_gen(s) != g {} }\n\
                fn k(s: &S) { let g = current_gen(s); copy(s); if generation_after_read(s) != g {} }";
    assert_eq!(generation_rereads(text), ["f"]);
}

#[test]
fn every_versioned_read_rechecks_through_the_fence() {
    let rereads: Vec<String> = module_files("morloc-runtime", "stream")
        .iter()
        .flat_map(|f| {
            let rel = f.strip_prefix(crate_dir("morloc-runtime").join("src")).unwrap().display().to_string();
            generation_rereads(&std::fs::read_to_string(f).unwrap()).into_iter().map(move |n| format!("{rel}::{n}"))
        })
        .collect();
    assert!(
        rereads.is_empty(),
        "SLOT-8: a second load of a slot's generation must go through generation_after_read, \
         whose fence orders the reads before it: {rereads:?}"
    );
}

#[test]
fn every_test_that_runs_a_dispatch_holds_the_test_arena() {
    struct Tests(Vec<String>);
    impl<'ast> Visit<'ast> for Tests {
        fn visit_item_fn(&mut self, f: &'ast syn::ItemFn) {
            let is_test = f.attrs.iter().any(|a| a.path().is_ident("test"));
            let body = f.block.to_token_stream().to_string().replace(' ', "");
            let dispatches = ["begin_dispatch(", "end_dispatch(", "pool_dispatch_packet("].iter().any(|c| body.contains(c));
            let guarded = ["init_test_shm(", "own_test_registry(", "own_test_shm("].iter().any(|g| body.contains(g));
            if is_test && dispatches && !guarded {
                self.0.push(f.sig.ident.to_string());
            }
            syn::visit::visit_item_fn(self, f);
        }
    }
    let mut tests = Tests(Vec::new());
    for f in walk(&rust_root().join("morloc-runtime/src"), &["rs"], &[]) {
        let text = std::fs::read_to_string(&f).unwrap();
        tests.visit_file(&syn::parse_file(&text).unwrap());
    }
    assert!(
        tests.0.is_empty(),
        "a dispatch ending collects every unowned fold cell and temp file in the process, so a test \
         that runs one must hold the test arena, which the tests that own such values hold exclusively: {:?}",
        tests.0
    );
}

#[test]
fn no_runtime_value_waits_for_another_thread_to_initialise_it() {
    const WAITING: [&str; 6] = ["OnceLock", "Once", "LazyLock", "OnceCell", "LazyCell", "Lazy"];
    let scan = scan_rust();
    let reaches_a_waiting_cell = |ty: &str| {
        let mut seen: HashSet<String> = HashSet::new();
        let mut todo: Vec<String> = idents(ty).into_iter().map(String::from).collect();
        while let Some(t) = todo.pop() {
            if WAITING.contains(&t.as_str()) {
                return true;
            }
            if seen.insert(t.clone()) {
                for part in scan.type_parts.get(&t).into_iter().flatten() {
                    todo.extend(idents(part).into_iter().map(String::from));
                }
            }
        }
        false
    };
    let waiting: Vec<String> = all_found(scan)
        .into_iter()
        .filter(|f| !f.test_only && (f.id.starts_with("morloc-runtime/") || f.id.starts_with("morloc-runtime-types/")))
        .filter(|f| reaches_a_waiting_cell(&f.ty))
        .map(|f| format!("{} ({})", f.id, f.ty))
        .collect();
    assert!(
        waiting.is_empty(),
        "FORK-9: a fork while another thread initialises these leaves the child waiting forever; \
         use morloc_runtime_types::publish_once::PublishOnce (INIT-3):\n{}",
        waiting.join("\n")
    );
}

/// The manifest's values are shared with the daemon's threads behind raw
/// pointers, which the static scan does not follow, so no type of the
/// manifest crate may hold a cell that waits for its builder.
#[test]
fn no_manifest_type_waits_for_another_thread_to_initialise_it() {
    const WAITING: [&str; 6] = ["OnceLock", "Once", "LazyLock", "OnceCell", "LazyCell", "Lazy"];
    struct Fields(Vec<String>);
    impl<'ast> syn::visit::Visit<'ast> for Fields {
        fn visit_field(&mut self, f: &'ast syn::Field) {
            self.0.push(f.ty.to_token_stream().to_string());
            syn::visit::visit_field(self, f);
        }
        fn visit_item_mod(&mut self, m: &'ast syn::ItemMod) {
            if !has_test_attr(&m.attrs) {
                syn::visit::visit_item_mod(self, m);
            }
        }
    }
    let mut waiting = Vec::new();
    for path in walk(&crate_dir("morloc-manifest").join("src"), &["rs"], &[]) {
        let file = syn::parse_file(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let mut fields = Fields(Vec::new());
        syn::visit::Visit::visit_file(&mut fields, &file);
        for ty in fields.0 {
            if idents(&ty).iter().any(|w| WAITING.contains(w)) {
                waiting.push(format!("{}: {ty}", path.display()));
            }
        }
    }
    assert!(
        waiting.is_empty(),
        "FORK-9: use morloc_runtime_types::publish_once::PublishOnce (INIT-3):\n{}",
        waiting.join("\n")
    );
}

#[test]
fn the_environment_is_written_only_by_its_checked_writers() {
    let writers = [
        "morloc-nexus/process.rs::set_startup_env",
        "morloc-nexus/process.rs::remove_startup_env",
        "morloc-runtime/run.rs::publish_run",
        "morloc-runtime/fork_policy.rs::set_test_env",
    ];
    let writing = ["env::set_var", "env::remove_var", "libc::setenv", "libc::unsetenv", "libc::putenv", "libc::clearenv"];
    let writing_calls: Vec<&Call> = scan_rust().calls.iter().filter(|c| writing.iter().any(|w| c.path.ends_with(w))).collect();
    let writes: Vec<String> =
        writing_calls.iter().filter(|c| !writers.contains(&c.site.as_str())).map(|c| format!("{}: {}", c.site, c.path)).collect();
    let sites: Vec<&str> = writing_calls.iter().map(|c| c.site.as_str()).collect();
    let gone: Vec<&str> = writers.iter().copied().filter(|w| !sites.contains(w)).collect();
    assert!(
        writes.is_empty(),
        "FORK-11: the environment is written only while the process has one thread, through \
         the nexus's set_startup_env / remove_startup_env, or in tests set_test_env:\n{}{}",
        writes.join("\n"),
        moved_note(&gone, &sites)
    );
}

#[test]
fn only_the_runtime_library_uses_generation_keyed_state() {
    let banned = ["process::token", "owner_word", "OwnerWord", "fork_generation::", "shm_lock", "ShmLock", "recoverable_lock", "RecoverableLock"];
    let mut uses = Vec::new();
    for krate in ["rustmorloc", "morloc-nexus"] {
        for f in walk(&crate_dir(krate).join("src"), &["rs"], &[]) {
            let text = std::fs::read_to_string(&f).unwrap();
            for b in banned.iter().filter(|b| text.contains(*b)) {
                uses.push(format!("{}: {b}", f.display()));
            }
        }
    }
    assert!(
        uses.is_empty(),
        "FORK-14: these crates link their own copy of the fork generation, which no fork handler changes:\n{}",
        uses.join("\n")
    );
}

#[test]
fn every_process_id_read_is_reviewed() {
    let scan = scan_rust();
    let reads: HashSet<&str> = scan.pid_reads.iter().map(|s| s.as_str()).collect();
    let mut binder_counts: HashMap<String, usize> = HashMap::new();
    for f in walk(&repo_root().join("binders"), &["c", "cpp", "hpp", "h", "py", "R", "rs"], &["nanoarrow"]) {
        let text = std::fs::read_to_string(&f).unwrap();
        let n = text.lines().filter(|l| l.contains("getpid(") || l.contains("os.getpid") || l.contains("Sys.getpid")).count();
        if n > 0 {
            binder_counts.insert(f.strip_prefix(repo_root()).unwrap().display().to_string(), n);
        }
    }
    let expected: HashMap<String, usize> = BINDER_PID_READS.iter().map(|(f, n)| (f.to_string(), *n)).collect();
    assert_eq!(binder_counts, expected, "FORK-14: binder process-id reads changed");
    let allowed: HashSet<String> = PID_READ_SITES.iter().map(|s| s.to_string()).collect();
    let reads: HashSet<String> = reads.into_iter().map(String::from).collect();
    if let Err(e) = sites_agree(&allowed, &reads) {
        panic!(
            "FORK-14: state inherited across fork is owned by fork generation; a process id names a process \
             to others (shared memory, files, logs). {e}"
        );
    }
}

#[test]
fn every_host_installs_the_panic_hook() {
    let repo = repo_root();
    let hosts = [
        (vec![crate_dir("morloc-nexus").join("src/lib.rs")], "fn nexus_main(", "morloc_install_panic_hook(Some("),
        (module_files("morloc-runtime", "pool_ffi"), "fn pool_main(", "panic_ffi::install(None)"),
        (vec![repo.join("binders/py/pymorloc.c")], "PyInit_pymorloc(void) {", "morloc_install_panic_hook(NULL)"),
        (vec![repo.join("binders/r/rmorloc.c")], "static void _r_init_impl(DllInfo *info) {", "morloc_install_panic_hook(NULL)"),
    ];
    for (files, entry, call) in hosts {
        let path = files[0].strip_prefix(&repo).unwrap().display().to_string();
        let text = files
            .iter()
            .map(|f| std::fs::read_to_string(f).unwrap())
            .find(|t| t.contains(entry))
            .unwrap_or_else(|| panic!("PANIC-1: {path} has no {entry}"));
        let start = text.find(entry).unwrap();
        let head: String = text[start..].lines().take(60).collect::<Vec<_>>().join("\n");
        assert!(head.contains(call), "PANIC-1: {path} must call {call} at the start of {entry}");
    }
}

#[test]
fn only_catch_scopes_catch_a_panic() {
    // PANIC-2: catch() is the only catch; stream/local.rs re-raises what it catches.
    let allowed = [
        "morloc-runtime-types/panic.rs::catch",
        "morloc-runtime/stream/local.rs::with_process_local_slot",
        "rustmorloc/lib.rs::dispatch_guard",
        "rustmorloc/lib.rs::mlc_try",
        // FMT-15: raised again as a failed conversion.
        "rustmorloc/lib.rs::crossing",
        // SLOT-25: holds a decoder's throw across the runtime call, then resumes it.
        "rustmorloc/lib.rs::next_decode",
        "rustmorloc/lib.rs::slice_begin",
        "rustmorloc/lib.rs::slice_decode",
        "rustmorloc/lib.rs::drop",
    ];
    let ours = ["morloc-runtime/", "morloc-runtime-types/", "morloc-nexus/", "rustmorloc/"];
    let catching: Vec<&str> = scan_rust()
        .calls
        .iter()
        .filter(|c| !c.test_only && c.path.ends_with("catch_unwind"))
        .filter(|c| ours.iter().any(|o| c.site.starts_with(o)))
        .map(|c| c.site.as_str())
        .collect();
    let stray: Vec<&str> = catching.iter().copied().filter(|s| !allowed.iter().any(|a| s.starts_with(a))).collect();
    let gone: Vec<&str> = allowed.iter().copied().filter(|a| !catching.iter().any(|s| s.starts_with(a))).collect();
    assert!(stray.is_empty(), "PANIC-2: catch_unwind outside a catch scope: {stray:?}{}", moved_note(&gone, &stray));
}

// SOLO-9
#[test]
fn the_static_runtime_crate_has_the_runtime_crates_dependencies() {
    let deps = |c: &str| {
        let text = std::fs::read_to_string(rust_root().join(c).join("Cargo.toml")).unwrap();
        let from = text.split_once("[dependencies]\n").unwrap().1;
        let table = from.split("\n[").next().unwrap();
        table.lines().filter(|l| !l.is_empty() && !l.starts_with('#')).map(String::from).collect::<Vec<_>>()
    };
    assert_eq!(deps("morloc-runtime"), deps("morloc-runtime-static"));
}

#[test]
fn every_crate_refuses_to_build_without_unwinding() {
    let repo = repo_root();
    for path in [
        "runtime/morloc-runtime/src/lib.rs",
        "binders/rust/rustmorloc/src/lib.rs",
        "runtime/morloc-nexus/src/lib.rs",
        "binders/rust/pool.rs",
    ] {
        let text = std::fs::read_to_string(repo.join(path)).unwrap();
        assert!(
            text.contains("#[cfg(not(panic = \"unwind\"))]\ncompile_error!("),
            "PANIC-8: {path} must refuse to compile unless panics unwind"
        );
    }
}

/// Finds `#[no_mangle]` functions outside a private `c_abi` module, and paths
/// through `c_abi` outside it and outside test code.
struct CAbiRule {
    in_c_abi: bool,
    in_test: bool,
    found: Vec<String>,
}

fn exported(attrs: &[syn::Attribute]) -> bool {
    attrs.iter().any(|a| {
        let t = a.to_token_stream().to_string().replace(' ', "");
        t == "#[no_mangle]" || t == "#[unsafe(no_mangle)]" || t.starts_with("#[export_name") || t.starts_with("#[unsafe(export_name")
    })
}

impl<'ast> Visit<'ast> for CAbiRule {
    fn visit_item_mod(&mut self, m: &'ast syn::ItemMod) {
        let (c, t) = (self.in_c_abi, self.in_test);
        if m.ident == "c_abi" {
            if !matches!(m.vis, syn::Visibility::Inherited) {
                self.found.push("a c_abi module is not private".into());
            }
            self.in_c_abi = true;
        }
        self.in_test |= has_test_attr(&m.attrs);
        syn::visit::visit_item_mod(self, m);
        (self.in_c_abi, self.in_test) = (c, t);
    }
    fn visit_item_fn(&mut self, f: &'ast syn::ItemFn) {
        if !self.in_c_abi && exported(&f.attrs) {
            self.found.push(format!("{} is exported outside c_abi", f.sig.ident));
        }
        syn::visit::visit_item_fn(self, f);
    }
    fn visit_impl_item_fn(&mut self, f: &'ast syn::ImplItemFn) {
        if exported(&f.attrs) {
            self.found.push(format!("{} is exported from an impl", f.sig.ident));
        }
        syn::visit::visit_impl_item_fn(self, f);
    }
    fn visit_foreign_item_fn(&mut self, f: &'ast syn::ForeignItemFn) {
        // SOLO-7: the unwinder is C, and libc declares no part of it.
        let unwinder = ["unw_init_local", "unw_step", "unw_get_reg"].iter().any(|n| f.sig.ident == n);
        if !self.in_test && !unwinder {
            self.found.push(format!("{} is declared foreign, so a call to it crosses a C boundary", f.sig.ident));
        }
    }
    fn visit_use_tree(&mut self, u: &'ast syn::UseTree) {
        if !self.in_c_abi && !self.in_test && u.to_token_stream().to_string().split(|c: char| !c.is_alphanumeric() && c != '_').any(|w| w == "c_abi") {
            self.found.push(format!("use {} names a C entry point", u.to_token_stream()));
        }
    }
    fn visit_path(&mut self, p: &'ast syn::Path) {
        if !self.in_c_abi && !self.in_test && p.segments.iter().any(|s| s.ident == "c_abi") {
            self.found.push(format!("{} names a C entry point", p.to_token_stream()));
        }
        syn::visit::visit_path(self, p);
    }
}

#[test]
fn rust_code_calls_the_rust_function_behind_a_c_entry_point() {
    let mut found = Vec::new();
    for path in walk(&rust_root().join("morloc-runtime").join("src"), &["rs"], &[]) {
        let file = syn::parse_file(&std::fs::read_to_string(&path).unwrap()).unwrap();
        let mut rule = CAbiRule { in_c_abi: false, in_test: false, found: Vec::new() };
        rule.visit_file(&file);
        found.extend(rule.found.into_iter().map(|f| format!("{}: {f}", path.display())));
    }
    assert!(found.is_empty(), "DAEMON-9: {}", found.join("\n"));
}

// SHM-13: a binding resolves a received reference only through
// mlc_packet_block; every other rel2abs in a binding resolves a relptr
// nested inside a value or a block the binding made itself. A change here
// is reviewed against that rule before the count is updated.
const BINDING_REL2ABS: &[(&str, usize)] = &[
    ("binders/cpp/cppmorloc.cpp", 2),
    ("binders/cpp/cppmorloc.hpp", 2),
    ("binders/cpp/mlc_arrow.hpp", 1),
    ("binders/cpp/pool.cpp", 1),
    ("binders/py/pymorloc.c", 1),
    ("binders/r/rmorloc.c", 2),
    ("binders/rust/rustmorloc/src/lib.rs", 6),
];

#[test]
fn bindings_resolve_received_references_only_through_the_check() {
    let repo = repo_root();
    let mut files = walk(&repo.join("binders"), &["c", "cpp", "hpp", "h"], &[]);
    files.extend(walk(&crate_dir("rustmorloc").join("src"), &["rs"], &[]));
    let mut counts: HashMap<String, usize> = HashMap::new();
    for f in &files {
        let text = std::fs::read_to_string(f).unwrap();
        let n: usize = text
            .lines()
            .filter(|l| {
                let t = l.trim_start();
                !(t.starts_with("//") || t.starts_with("/*") || t.starts_with("* ") || t.starts_with("*/") || t == "*")
            })
            .map(|l| l.matches("rel2abs").count())
            .sum();
        if n > 0 {
            let rel = f.strip_prefix(&repo).unwrap().to_string_lossy().into_owned();
            counts.insert(rel, n);
        }
    }
    let expected: HashMap<String, usize> = BINDING_REL2ABS.iter().map(|(f, n)| (f.to_string(), *n)).collect();
    assert_eq!(counts, expected, "SHM-13: rel2abs uses in the bindings changed; a received reference must go through mlc_packet_block");
    for f in &files {
        let text = std::fs::read_to_string(f).unwrap();
        assert!(
            !text.contains("data.generation") && !text.contains("PKT_GENERATION"),
            "SHM-13: {} reads a packet's generation; only the runtime's check may",
            f.display()
        );
    }
}

#[test]
fn only_the_check_and_the_builder_touch_a_packets_generation() {
    let builder = module_files("morloc-runtime", "packet_ffi");
    let text: String = builder.iter().map(|f| std::fs::read_to_string(f).unwrap()).collect();
    assert_eq!(
        text.matches("PKT_GENERATION_OFF").count(),
        5,
        "SHM-13: a packet's generation is written by make_rptr_data_packet, read by rptr_check, and cleared \
         by two tests; anything else must not touch it"
    );
    for f in rust_sources() {
        if f.ends_with("morloc-runtime-types/src/packet.rs") || f.ends_with("source_rules.rs") {
            continue;
        }
        let text = std::fs::read_to_string(&f).unwrap();
        let is_builder = builder.contains(&f);
        let other = if is_builder { &text[..] } else { text.split("#[cfg(test)]").next().unwrap() };
        assert!(
            (!other.contains("PKT_GENERATION_OFF") || is_builder) && !other.contains("data.generation"),
            "SHM-13: {} touches a packet's generation outside the check, the builder and CommandData",
            f.display()
        );
    }
}

// SLOT-37: the libmorloc calls that may wait for an output stream's slot
// lock or its queue.
const PY_NOGIL_CALLS: &[&str] = &[
    "mlc_write_begin",
    "mlc_write_wait",
    "mlc_write_commit",
    "mlc_write_abort",
    "mlc_write",
    "mlc_flush",
    "mlc_close",
    "mlc_open_stdout",
    "mlc_open_stderr",
    "mlc_reclaim_stdio_after_dispatch",
];

fn gil_held_calls(text: &str, names: &[&str]) -> Vec<String> {
    let mut released = false;
    let mut found = Vec::new();
    for (n, line) in text.lines().enumerate() {
        let t = line.trim_start();
        if t.starts_with("Py_BEGIN_ALLOW_THREADS") {
            released = true;
        } else if t.starts_with("Py_END_ALLOW_THREADS") {
            released = false;
        }
        if released || t.starts_with("//") || t.starts_with("#define") || t.contains("PyTRY_NOGIL(") {
            continue;
        }
        for name in names {
            let hit = line.match_indices(name).any(|(at, _)| {
                let before = line[..at].chars().next_back();
                let after = line[at + name.len()..].chars().next();
                !before.is_some_and(|c| is_ident_char(c) || c == '"') && matches!(after, Some('(') | Some(','))
            });
            if hit {
                found.push(format!("{}: {}", n + 1, t));
            }
        }
    }
    found
}

#[test]
fn a_python_call_that_may_wait_for_a_stream_lock_is_found() {
    let text = "    int32_t rc = mlc_close(h, &e);\n    PyTRY(mlc_open_stdout, s);\n    PyTRY_NOGIL(h, mlc_open_stderr, s);\n    Py_BEGIN_ALLOW_THREADS\n    mlc_write_commit(r, &e);\n    Py_END_ALLOW_THREADS\n    {\"mlc_close\", pybinding__mlc_close, 0},\n    rc = mlc_write(1, h, v, &e);\n";
    let found = gil_held_calls(text, PY_NOGIL_CALLS);
    assert_eq!(
        found,
        vec![
            "1: int32_t rc = mlc_close(h, &e);".to_string(),
            "2: PyTRY(mlc_open_stdout, s);".to_string(),
            "8: rc = mlc_write(1, h, v, &e);".to_string(),
        ]
    );
}

#[test]
fn python_waits_for_a_stream_lock_only_without_the_gil() {
    let text = std::fs::read_to_string(repo_root().join("binders/py/pymorloc.c")).unwrap();
    let found = gil_held_calls(&text, PY_NOGIL_CALLS);
    assert!(found.is_empty(), "SLOT-37: pymorloc.c calls these holding the GIL:\n{}", found.join("\n"));
    assert!(!text.contains("Py_mod_gil"), "SLOT-37: an in-place batch's sizes hold only while the GIL is held");
}

#[test]
fn every_rust_crate_in_the_repository_is_scanned() {
    fn manifests(dir: &Path, out: &mut Vec<PathBuf>) {
        for e in std::fs::read_dir(dir).unwrap().flatten() {
            let p = e.path();
            if p.is_dir() {
                if p.file_name().is_some_and(|n| n != "target") {
                    manifests(&p, out);
                }
            } else if p.file_name().is_some_and(|n| n == "Cargo.toml") {
                out.push(p);
            }
        }
    }
    let mut found = Vec::new();
    for top in ["runtime", "binders"] {
        manifests(&repo_root().join(top), &mut found);
    }
    let shared = crate_dir("morloc-runtime-static");
    let toml = std::fs::read_to_string(shared.join("Cargo.toml")).unwrap();
    assert!(toml.contains("path = \"../morloc-runtime/src/lib.rs\""), "its sources are morloc-runtime's");
    assert_eq!(std::fs::read_dir(&shared).unwrap().count(), 1, "it has no source of its own");
    let unscanned: Vec<String> = found
        .iter()
        .map(|f| f.parent().unwrap().to_path_buf())
        .filter(|dir| *dir != rust_root() && *dir != shared && !CRATES.iter().any(|k| crate_dir(k) == *dir))
        .map(|dir| dir.display().to_string())
        .collect();
    assert!(unscanned.is_empty(), "crates the source rules do not scan (add them to CRATES): {unscanned:?}");
}

/// The versions, sources and checksums a lock pins for each package name.
fn lock_pins(text: &str) -> HashMap<String, HashSet<String>> {
    let mut pins: HashMap<String, HashSet<String>> = HashMap::new();
    for block in text.split("[[package]]").skip(1) {
        let field = |k: &str| {
            block.lines().find_map(|l| l.strip_prefix(&format!("{k} = "))).map(|v| v.trim_matches('"').to_string())
        };
        if let Some(name) = field("name") {
            let pin = format!("{} {} {}", field("version").unwrap_or_default(), field("source").unwrap_or_default(), field("checksum").unwrap_or_default());
            pins.entry(name).or_default().insert(pin);
        }
    }
    pins
}

#[test]
fn the_rust_binding_lock_agrees_with_the_runtime_lock() {
    let runtime = lock_pins(&std::fs::read_to_string(rust_root().join("Cargo.lock")).unwrap());
    let binding = lock_pins(&std::fs::read_to_string(crate_dir("rustmorloc").join("Cargo.lock")).unwrap());
    let mut differ: Vec<String> = binding
        .iter()
        .filter(|(name, pins)| !name.starts_with("morloc") && runtime.get(*name).is_some_and(|r| !pins.is_subset(r)))
        .map(|(name, pins)| format!("{name}: binding {pins:?}, runtime {:?}", runtime[name]))
        .collect();
    differ.sort();
    assert!(differ.is_empty(), "the Rust binding pins another version of a crate the runtime uses:\n{}", differ.join("\n"));
    let entry = |text: &str| {
        text.split("[[package]]").find(|b| b.lines().any(|l| l == "name = \"morloc-runtime-types\"")).map(str::trim).map(String::from)
    };
    assert_eq!(
        entry(&std::fs::read_to_string(crate_dir("rustmorloc").join("Cargo.lock")).unwrap()),
        entry(&std::fs::read_to_string(rust_root().join("Cargo.lock")).unwrap()),
        "the Rust binding's lock describes another morloc-runtime-types than the runtime's (regenerate it from the runtime lock)"
    );
}


/// Names that share the prefix but are not environment variables.
const NOT_ENV: &[&str] = &[
    "MORLOC_ABI_VERSION", "MORLOC_BINDING_BUILD_ID", "MORLOC_BOOL", "MORLOC_COMPANION_NAMES", "MORLOC_FLOAT32", "MORLOC_FLOAT64", "MORLOC_INT",
    "MORLOC_INTERNAL_ABORT", "MORLOC_MAP", "MORLOC_NIL", "MORLOC_PRIMARY_VOLUME", "MORLOC_STRING", "MORLOC_TUPLE",
    "MORLOC_UINT8", "MORLOC_X_DAT", "MORLOC_X_LETS",
];

/// Files that may name an environment variable as a literal: the table, and
/// this test.
const ENV_NAMERS: &[&str] = &["morloc-runtime-types/src/env.rs", "morloc-runtime/src/source_rules.rs"];

/// Files that name retired variables on purpose: to refuse them, or to test
/// that they are refused.
const RETIRED_NAMERS: &[&str] = &[
    "library/Morloc/Env.hs",
    "test-suite/unit/EnvTests.hs",
    "test-suite/golden/runtime/env-hygiene/",
];

/// The `_?MORLOC_*` names inside the string literals of `text` (a source in
/// the language of `ext`), with whether the literal is the name alone.
fn env_literals(text: &str, ext: &str) -> Vec<(String, bool)> {
    let single = matches!(ext, "py" | "R" | "r");
    let mut out = Vec::new();
    for line in text.lines() {
        let b: Vec<char> = line.chars().collect();
        let mut i = 0;
        while i < b.len() {
            let q = b[i];
            if q == '"' || (single && q == '\'') {
                let start = i + 1;
                let mut j = start;
                while j < b.len() && b[j] != q {
                    j += if b[j] == '\\' { 2 } else { 1 };
                }
                let lit: String = b[start..j.min(b.len())].iter().collect();
                for (k, _) in lit.match_indices("MORLOC_") {
                    let from = if k > 0 && lit.as_bytes()[k - 1] == b'_' { k - 1 } else { k };
                    if from > 0 && is_ident_char(lit[..from].chars().next_back().unwrap()) {
                        continue;
                    }
                    let name: String = lit[from..].chars().take_while(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || *c == '_').collect();
                    let name = name.trim_end_matches('_').to_string();
                    let whole = name == lit;
                    out.push((name, whole));
                }
                i = j + 1;
            } else {
                i += 1;
            }
        }
    }
    out
}

#[test]
fn an_environment_literal_is_found_with_or_without_its_underscore() {
    let found = env_literals("x = getenv(\"_MORLOC_RUN_DIR\"); y = \"set MORLOC_SHM=off\"; z = \"__MORLOC_SCHEMA\"", "c");
    assert_eq!(found, vec![("_MORLOC_RUN_DIR".to_string(), true), ("MORLOC_SHM".to_string(), false)]);
    assert_eq!(env_literals("os.environ.get('MORLOC_HOME')", "py"), vec![("MORLOC_HOME".to_string(), true)]);
    assert!(env_literals("fn f<'a>(x: &'a str) // MORLOC_HOME", "rs").is_empty());
}

#[test]
fn every_environment_variable_named_in_code_is_declared() {
    let rows: Vec<(String, bool)> = std::fs::read_to_string(model_dir().join("env.tsv"))
        .unwrap()
        .lines()
        .skip(1)
        .map(|l| {
            let mut cols = l.split('\t');
            (cols.next().unwrap_or_default().to_string(), cols.next() == Some("retired"))
        })
        .collect();
    let declared: HashSet<&str> = rows.iter().filter(|(_, r)| !r).map(|(n, _)| n.as_str()).collect();
    let retired: HashSet<&str> = rows.iter().filter(|(_, r)| *r).map(|(n, _)| n.as_str()).collect();
    let root = repo_root();
    let skip = ["/target/", "-build/", ".tmp.", "/.stack-work/", "__pycache__"];
    let mut problems = Vec::new();
    for dir in ["library", "executable", "runtime", "binders", "test-suite"] {
        for file in walk(&root.join(dir), &["rs", "c", "h", "hpp", "cpp", "R", "r", "py", "hs"], &skip) {
            let rel = file.strip_prefix(&root).unwrap().to_string_lossy().into_owned();
            if ENV_NAMERS.iter().any(|n| rel.ends_with(n)) {
                continue;
            }
            let ext = file.extension().unwrap().to_string_lossy().into_owned();
            let Ok(text) = std::fs::read_to_string(&file) else { continue };
            for (name, whole) in env_literals(&text, &ext) {
                if NOT_ENV.contains(&name.as_str()) {
                    continue;
                }
                if retired.contains(name.as_str()) {
                    if !RETIRED_NAMERS.iter().any(|n| rel.starts_with(n)) {
                        problems.push(format!("{rel}: {name} is retired in model/runtime/env.tsv; name its replacement"));
                    }
                } else if !declared.contains(name.as_str()) {
                    problems.push(format!("{rel}: {name} is not declared in model/runtime/env.tsv"));
                } else if whole && ext == "rs" && !rel.starts_with("test-suite/") {
                    problems.push(format!("{rel}: names {name} as a literal; use morloc_runtime_types::env (ENV-2)"));
                }
            }
        }
    }
    problems.sort();
    problems.dedup();
    assert!(problems.is_empty(), "ENV-2:\n{}", problems.join("\n"));
}

#[test]
fn every_compiler_and_runtime_source_is_ascii() {
    let root = repo_root();
    let exts = ["hs", "rs", "c", "h", "cpp", "hpp", "py", "R", "r", "yaml"];
    let offenders: Vec<String> = ["library", "executable", "runtime", "binders"]
        .iter()
        .flat_map(|d| walk(&root.join(d), &exts, &["/target/", "nanoarrow", "/.claude/"]))
        .filter_map(|p| {
            let bytes = std::fs::read(&p).unwrap();
            let line = bytes.split(|b| *b == b'\n').position(|l| !l.is_ascii())?;
            Some(format!("{}:{}", p.strip_prefix(&root).unwrap().display(), line + 1))
        })
        .collect();
    assert!(offenders.is_empty(), "non-ASCII source lines:\n{}", offenders.join("\n"));
}
