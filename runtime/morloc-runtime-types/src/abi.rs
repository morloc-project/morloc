//! C-ABI argument structs of libmorloc functions that the nexus and the Rust
//! binding call.

/// The C `mlc_ifile_walk_arg`: one runtime argument of an `@ifile_walk` bracket
/// step, present when `has` is 1.
#[repr(C)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct IFileWalkArg {
    pub has: u8,
    pub _pad: [u8; 7],
    pub value: i64,
}

impl IFileWalkArg {
    pub const ABSENT: IFileWalkArg = IFileWalkArg { has: 0, _pad: [0; 7], value: 0 };

    pub fn opt(v: Option<i64>) -> IFileWalkArg {
        IFileWalkArg { has: v.is_some() as u8, _pad: [0; 7], value: v.unwrap_or(0) }
    }
}

/// The C `morloc_space_t`: where a value's relptrs lead. Shared memory when
/// `base` is null, else an inline payload of `len` bytes at `base`.
#[repr(C)]
#[derive(Clone, Copy)]
pub struct MorlocSpace {
    pub base: *const u8,
    pub len: usize,
}

impl MorlocSpace {
    pub const SHM: MorlocSpace = MorlocSpace { base: std::ptr::null(), len: 0 };

    pub fn payload(base: *const u8, len: usize) -> MorlocSpace {
        MorlocSpace { base, len }
    }
}

/// The C `resources_t` of a remote call: memory in GB, walltime in seconds,
/// cpus and gpus.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct Resources {
    pub memory: i32,
    pub time: i32,
    pub cpus: i32,
    pub gpus: i32,
}
