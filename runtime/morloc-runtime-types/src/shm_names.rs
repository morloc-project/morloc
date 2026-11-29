//! Names of a program's shared-memory objects and of the files that record
//! them (SHM-12), shared by libmorloc, which makes them, and the nexus, which
//! sweeps them.
//!
//! ```text
//! basename   /mlc-<pid:6hex>-<hash:8hex>-<gen:4hex>
//! volume     <basename>-<vol:4hex>
//! companion  <basename>.<suffix>
//! marker     <fallback dir>/<name without '/'>.shm
//! ```
//!
//! One shape serves every platform: macOS wants the leading `/` and caps a
//! name at PSHMNAMLEN (31, the `/` included).

/// The start of every object name, after its `/`.
pub const PREFIX: &str = "mlc-";

/// Suffix of the file that records a shared-memory object.
pub const MARKER_SUFFIX: &str = ".shm";

/// Length of `MORLOC_COMPANION_NAMES`, the companions a crash sweep removes.
pub const MAX_COMPANIONS: usize = 16;

/// Companion suffix of the stream registry.
pub const REGISTRY: &str = "reg";

/// Companion suffix of the shared-memory counters.
pub const STATS: &str = "stats";

/// The generation-0 basename of a program run by `pid` with job hash `hash`.
pub fn basename(pid: u32, hash: u64) -> String {
    format!("/{PREFIX}{:06x}-{:08x}-0000", pid, hash & 0xffff_ffff)
}

/// `base`, a generation-0 basename, with its generation field set to
/// `generation`.
pub fn basename_for_generation(base: &str, generation: u64) -> String {
    debug_assert!(base.len() >= 4, "shm basename too short: {:?}", base);
    debug_assert!(generation <= 0xffff, "recovery generation overflows the 4-hex field: {}", generation);
    let core = &base[..base.len().saturating_sub(4)];
    format!("{}{:04x}", core, generation)
}

/// What every volume name of `basename` starts with.
pub fn volume_prefix(basename: &str) -> String {
    format!("{basename}-")
}

/// Volume `index` of `basename`. Indices are below `MAX_VOLUME_NUMBER`, so
/// four hex digits are exact.
pub fn volume_name(basename: &str, index: usize) -> String {
    format!("{basename}-{index:04x}")
}

/// Write `index` as `volume_name` does, at `buf[at..at + 4]`, without
/// allocating; returns `at + 4`.
pub fn write_volume_index(buf: &mut [u8], at: usize, index: u16) -> usize {
    const HEX: &[u8; 16] = b"0123456789abcdef";
    for (k, shift) in [12, 8, 4, 0].into_iter().enumerate() {
        buf[at + k] = HEX[((index >> shift) & 0xf) as usize];
    }
    at + 4
}

/// The basename and index of a volume name; index 0 when it has none.
pub fn split_volume_name(name: &str) -> (&str, usize) {
    match name.rsplit_once('-') {
        Some((b, i)) => (b, usize::from_str_radix(i, 16).unwrap_or(0)),
        None => (name, 0),
    }
}

/// Whether `file` names a volume of the basename whose `/` is stripped, `stem`.
pub fn is_volume_of(stem: &str, file: &str) -> bool {
    file.strip_prefix(stem)
        .and_then(|r| r.strip_prefix('-'))
        .is_some_and(|hex| hex.len() == 4 && hex.bytes().all(|b| b.is_ascii_hexdigit()))
}

/// Companion `suffix` of `basename`.
pub fn companion_name(basename: &str, suffix: &str) -> String {
    format!("{basename}.{suffix}")
}

/// The file-backed form of object `name` in directory `dir`.
pub fn fallback_file(dir: &str, name: &str) -> String {
    format!("{}/{}", dir.trim_end_matches('/'), name.trim_start_matches('/'))
}

/// The marker of object `name` in directory `dir`.
pub fn marker_file(dir: &str, name: &str) -> String {
    format!("{}{MARKER_SUFFIX}", fallback_file(dir, name))
}

/// The object a marker file names, without its `/`, if it is morloc's.
pub fn object_of_marker(file: &str) -> Option<&str> {
    file.strip_suffix(MARKER_SUFFIX).filter(|o| o.starts_with(PREFIX))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shm_types::MAX_VOLUME_NUMBER;

    #[test]
    fn the_longest_names_fit_macos_pshmnamlen() {
        const PSHMNAMLEN: usize = 31;
        let base = basename_for_generation(&basename(0xff_ffff, 0xffff_ffff), 0xffff);
        assert_eq!(base, "/mlc-ffffff-ffffffff-ffff");
        let volume = volume_name(&base, MAX_VOLUME_NUMBER - 1);
        let registry = companion_name(&base, REGISTRY);
        assert!(volume.len() <= PSHMNAMLEN, "volume '{}' is {} chars", volume, volume.len());
        assert!(registry.len() <= PSHMNAMLEN, "registry '{}' is {} chars", registry, registry.len());
    }

    #[test]
    fn a_volume_name_is_written_the_same_with_and_without_allocating() {
        let base = basename(0x4d2, 0xdead_beef);
        let prefix = volume_prefix(&base);
        for idx in [0usize, 1, 7, 42, 0x1234, MAX_VOLUME_NUMBER - 1] {
            let mut buf = [0u8; 64];
            buf[..prefix.len()].copy_from_slice(prefix.as_bytes());
            let end = write_volume_index(&mut buf, prefix.len(), idx as u16);
            let name = volume_name(&base, idx);
            assert_eq!(&buf[..end], name.as_bytes());
            assert_eq!(split_volume_name(&name), (base.as_str(), idx));
            assert!(is_volume_of(base.trim_start_matches('/'), name.trim_start_matches('/')));
        }
        assert!(!is_volume_of("mlc-a", "mlc-a.reg"));
        assert!(!is_volume_of("mlc-a", "mlc-a-12345"));
    }

    #[test]
    fn a_marker_names_its_object() {
        let name = volume_name(&basename(1, 2), 1);
        let marker = marker_file("/run/x/", &name);
        assert_eq!(marker, "/run/x/mlc-000001-00000002-0000-0001.shm");
        let file = marker.rsplit('/').next().unwrap();
        assert_eq!(object_of_marker(file), Some(name.trim_start_matches('/')));
        assert_eq!(object_of_marker("other.shm"), None);
    }
}
