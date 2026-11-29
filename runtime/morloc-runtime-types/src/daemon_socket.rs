//! The daemon's C-ABI structs, shared by libmorloc.so and the nexus.

use std::ffi::c_char;

/// The C `morloc_socket_t`.
#[repr(C)]
pub struct MorlocSocket {
    pub lang: *mut c_char,
    pub syscmd: *mut *mut c_char,
    pub socket_filename: *mut c_char,
    pub pid: i32,
}

/// The C `daemon_config_t`.
///
/// Port sentinel convention:
/// - `tcp_port` / `http_port` == -1 -> listener not configured.
/// - `tcp_port` / `http_port` ==  0 -> bind ephemeral; OS picks a port.
/// - 0..=65535 otherwise -> bind that specific port.
#[repr(C)]
pub struct DaemonConfig {
    pub unix_socket_path: *const c_char,
    pub tcp_port: i32,
    pub http_port: i32,
    pub port_file_path: *const c_char,
    pub pool_check_fn: Option<unsafe extern "C" fn(*mut MorlocSocket, usize)>,
    pub pool_alive_fn: Option<unsafe extern "C" fn(usize) -> bool>,
    pub n_pools: usize,
    pub eval_timeout: i32,
    /// When true, `call` results over the Unix socket / TCP transports are
    /// returned as a raw morloc data packet instead of a JSON envelope.
    pub output_packet: bool,
    /// zstd preset (0..=9) for `output_packet` results; 0 = no compression.
    pub compression_level: u8,
    // DAEMON-6
    pub stop_pools_fn: Option<unsafe extern "C" fn()>,
    // DAEMON-6
    pub emergency_exit_fn: Option<unsafe extern "C" fn(i32)>,
}

/// The C `daemon_response_t`. `error_kind` is one of the
/// `daemon_error` kinds.
#[repr(C)]
pub struct DaemonResponse {
    pub id: *mut c_char,
    pub success: bool,
    pub error_kind: i32,
    pub result_json: *mut c_char,
    pub error: *mut c_char,
    /// Raw morloc data-packet bytes for the `-f packet` daemon wire, or a
    /// media-typed return; null otherwise.
    pub result_bytes: *mut u8,
    pub result_len: usize,
    /// Media type (`@mime`) of a media-typed return in `result_bytes`; null
    /// otherwise.
    pub mime: *mut c_char,
    pub action: *mut c_char,
    pub result_text: bool,
}

/// How many calls a server of `n_pools` pools runs at once (DAEMON-16).
pub fn daemon_workers(n_pools: usize) -> usize {
    n_pools.saturating_add(4).clamp(4, 32)
}
