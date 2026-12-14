use std::ffi::{CStr, CString, c_char};

#[derive(Debug, thiserror::Error)]
pub enum MorlocError {
    #[error("shared memory error: {0}")]
    Shm(String),
    #[error("packet error: {0}")]
    Packet(String),
    #[error("schema error: {0}")]
    Schema(String),
    #[error("serialization error: {0}")]
    Serialization(String),
    #[error("IPC error: {0}")]
    Ipc(String),
    #[error("IO error: {0}")]
    Io(#[from] std::io::Error),
    #[error("null pointer")]
    NullPointer,
    #[error("{0}")]
    Other(String),
    /// The downstream reader closed the pipe (PANIC-13).
    #[error("broken pipe")]
    PipeClosed,
    /// A failure `@try` catches (FAIL-4): a throw, or a failed input
    /// check other than of packet bytes, which are `Packet` (PANIC-13).
    #[error("{0}")]
    UserThrow(String),
    /// A rejected input value, located in the reader's text but not yet
    /// rendered against it (CLI-23).
    #[error("{0}")]
    InputAt(Box<InputAt>),
    /// A rejected input value, rendered (CLI-23).
    #[error("{}", .0.summary())]
    Input(Box<crate::input_report::InputReport>),
}

/// A rejected input value at a byte offset of the text being read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InputAt {
    /// Byte offset of the offending token, relative to the text the
    /// raising code read; each layer adds its own base as the error
    /// leaves it.
    pub offset: usize,
    /// What was expected or what is wrong, e.g. `expected an integer`.
    pub reason: String,
    /// Whether the report appends `, got <the token at the offset>`.
    pub got: bool,
}

impl std::fmt::Display for InputAt {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} (at byte {})", self.reason, self.offset)
    }
}

impl MorlocError {
    /// An input error at `offset` whose reason is followed by the token
    /// found there.
    pub fn input_got(offset: usize, reason: impl Into<String>) -> MorlocError {
        MorlocError::InputAt(Box::new(InputAt { offset, reason: reason.into(), got: true }))
    }

    /// An input error at `offset` whose reason stands alone.
    pub fn input_at(offset: usize, reason: impl Into<String>) -> MorlocError {
        MorlocError::InputAt(Box::new(InputAt { offset, reason: reason.into(), got: false }))
    }

    /// This error as plain text for a receiver that does not decode input
    /// reports, such as a pool: a report becomes its summary line.
    pub fn humanized(self) -> MorlocError {
        match self {
            MorlocError::Input(r) => MorlocError::Other(r.summary()),
            e => e,
        }
    }

    /// This error with an unrendered input offset moved by `base`.
    pub fn rebased(self, base: usize) -> MorlocError {
        match self {
            MorlocError::InputAt(mut a) => {
                a.offset += base;
                MorlocError::InputAt(a)
            }
            e => e,
        }
    }
}

/// A `malloc`ed copy of `s`, which the receiver releases with `free()`.
pub fn malloc_cstr(s: &CStr) -> *mut c_char {
    let bytes = s.to_bytes_with_nul();
    unsafe {
        let p = libc::malloc(bytes.len()) as *mut u8;
        if p.is_null() {
            crate::panic::fatal("out of memory copying a string for the caller")
        }
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), p, bytes.len());
        p as *mut c_char
    }
}

/// Write a MorlocError into the C ERRMSG convention.
///
/// # Safety
/// `errmsg` must be a valid, non-dangling pointer to a `*mut c_char` (i.e., `char**`).
/// The caller frees the string with `libc::free`.
pub unsafe fn set_errmsg(errmsg: *mut *mut c_char, err: &MorlocError) {
    if !errmsg.is_null() {
        let text = match err {
            MorlocError::Input(r) => r.encode(),
            e => e.to_string(),
        };
        let cleaned: String = text.chars().map(|c| if c == '\0' { '?' } else { c }).collect();
        let cstr = CString::new(cleaned).expect("NUL bytes were substituted");
        *errmsg = malloc_cstr(&cstr);
    }
}

/// Clear the ERRMSG pointer (must be called at FFI entry).
///
/// # Safety
/// `errmsg` must be a valid pointer to a `*mut c_char`.
pub unsafe fn clear_errmsg(errmsg: *mut *mut c_char) {
    if !errmsg.is_null() {
        *errmsg = std::ptr::null_mut();
    }
}

/// The reason a callee wrote to `err` for its failure, taken over from the
/// C allocation.
///
/// # Safety
/// `err` must be null or a `malloc`ed NUL-terminated string.
pub unsafe fn take_reason(err: *mut c_char) -> MorlocError {
    // PANIC-13
    if err.is_null() {
        crate::panic::fatal("a runtime call failed without giving a reason")
    }
    let text = CStr::from_ptr(err).to_string_lossy().into_owned();
    libc::free(err as *mut libc::c_void);
    match crate::input_report::InputReport::decode(&text) {
        Some(r) => MorlocError::Input(Box::new(r)),
        None => MorlocError::Other(text),
    }
}
