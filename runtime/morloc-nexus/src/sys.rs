//! Every libmorloc function and static the nexus uses, declared once.

use std::ffi::{c_char, c_void};
use std::sync::atomic::AtomicPtr;

use morloc_runtime_types::abi::IFileWalkArg;
use morloc_runtime_types::cschema::CSchema;
use morloc_runtime_types::daemon_socket::{DaemonConfig, DaemonResponse, MorlocSocket};
use morloc_runtime_types::shm_names::MAX_COMPANIONS;
use morloc_runtime_types::shm_types::RelPtr;

extern "C" {
    pub static MORLOC_COMPANION_NAMES: [AtomicPtr<c_char>; MAX_COMPANIONS];
    pub fn abs2rel(ptr: *mut c_void, errmsg: *mut *mut c_char) -> isize;
    pub fn build_manifest_expr(json_str: *const c_char, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn cli_token_to_json(token: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> *mut c_char;
    pub fn daemon_dispatch(
        manifest: *mut c_void,
        request: *mut c_void,
        sockets: *mut c_void,
        shm_basename: *const c_char,
    ) -> *mut DaemonResponse;
    pub fn daemon_free_request(req: *mut c_void);
    pub fn daemon_free_response(resp: *mut c_void);
    pub fn daemon_parse_request(json: *const c_char, len: usize, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn daemon_run(
        config: *mut DaemonConfig,
        manifest: *mut c_void,
        sockets: *mut MorlocSocket,
        n_pools: usize,
        shm_basename: *const c_char,
    ) -> bool;
    pub fn daemon_set_eval_exposure(exposed: bool, allow_no_auth: bool);
    pub fn daemon_set_eval_policy(sandbox: bool, allowed: *const c_char);
    pub fn daemon_set_http_access(address: u32, token: *const c_char);
    pub fn daemon_set_output_media_bytes(on: bool) -> bool;
    pub fn free_argument_t(arg: *mut c_void);
    pub fn get_morloc_data_packet_error_message(data: *const u8, errmsg: *mut *mut c_char) -> *mut c_char;
    pub fn get_morloc_data_packet_value(
        data: *const u8,
        schema: *const CSchema,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn initialize_positional(value: *mut c_char) -> *mut c_void;
    pub fn initialize_unrolled(
        size: usize,
        default_value: *mut c_char,
        fields: *mut *mut c_char,
        default_fields: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn make_data_packet_from_flat(flat: *const u8, flat_size: usize, schema: *const CSchema) -> *mut u8;
    pub fn make_morloc_local_call_packet(
        midx: u32,
        arg_packets: *const *const u8,
        nargs: usize,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn make_standard_data_packet(relptr: isize, schema: *const CSchema) -> *mut u8;
    pub fn make_arrow_data_packet(relptr: isize, schema: *const CSchema) -> *mut u8;
    pub fn mlc_close(handle: i64, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_ifile_walk(
        handle: i64,
        path: *const c_char,
        args_ptr: *const IFileWalkArg,
        n_args: u64,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn mlc_inherit_reply(packet: *const u8, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_materialize_own_subpacket_from_bytes(
        bytes: *const u8,
        n: u64,
        elem_schema: *const CSchema,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn mlc_materialize_subpacket_from_bytes(
        bytes: *const u8,
        n: u64,
        elem_schema: *const CSchema,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn mlc_open(path: *const c_char, kind: u8, errmsg: *mut *mut c_char) -> i64;
    pub fn mlc_open_ostream(schema: *const CSchema, path: *const c_char, errmsg: *mut *mut c_char) -> i64;
    pub fn mlc_rewrite_packet_for_persistence(
        packet: *const u8,
        packet_len: usize,
        out_ptr: *mut *mut u8,
        out_len: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_save_voidstar(
        data: *const c_void,
        schema: *const CSchema,
        level: i64,
        path: *const c_char,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_set_stdout_level(level: u8, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_spawn_watched(
        socket_path: *const c_char,
        mid: u32,
        args: *const *const u8,
        nargs: usize,
        handle: i64,
        errmsg: *mut *mut c_char,
    ) -> bool;
    pub fn mlc_stdio_build_stream_header(
        handle: i64,
        buf_out: *mut *mut u8,
        len_out: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_stdio_slot_kind(handle: i64, kind_out: *mut u8, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_stdio_slot_schema(handle: i64, out_buf: *mut *mut c_char, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_trust_stage_file(path: *const c_char) -> i32;
    pub fn mlc_view_data_to_stream(
        in_path: *const c_char,
        out_path: *const c_char,
        compression_level: u8,
        out_subpackets: *mut u64,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_view_stream_to_stream(
        in_path: *const c_char,
        out_path: *const c_char,
        compression_level: u8,
        out_subpackets: *mut u64,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_write(level: i64, handle: i64, payload_voidstar: *const c_void, errmsg: *mut *mut c_char) -> i32;
    pub fn mlc_write_raw_subpacket(
        head: *const u8,
        head_len: u64,
        payload: *const u8,
        payload_len: u64,
        fd: i32,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn mlc_write_voidstar_data_packet_to_fd(
        data: *const c_void,
        schema: *const CSchema,
        level: u8,
        fd: libc::c_int,
        errmsg: *mut *mut c_char,
    ) -> i64;
    pub fn morloc_build_id() -> u64;
    pub fn morloc_call_in_process(packet: *mut u8, errmsg: *mut *mut c_char) -> *mut u8;
    pub fn morloc_child_group_leader_exited(pid: libc::c_int);
    pub fn morloc_claim_exit() -> bool;
    pub fn morloc_csv_infer(
        data: *const u8,
        data_len: usize,
        delimiter: u8,
        out_info: *mut *mut c_char,
        errmsg: *mut *mut c_char,
    ) -> bool;
    pub fn morloc_custody_adopt(handle: i64, errmsg: *mut *mut c_char) -> i32;
    pub fn morloc_custody_finish_all(status: u8);
    pub fn morloc_custody_finish_stdio(status: u8);
    pub fn morloc_custody_host_start();
    pub fn morloc_custody_one_stderr_stream(on: bool);
    pub fn morloc_custody_open(
        mode: u8,
        path: *const u8,
        path_len: usize,
        schema: *const u8,
        schema_len: usize,
        pid: u32,
        start: u64,
        call_id: u64,
        errmsg: *mut *mut c_char,
    ) -> i64;
    pub fn morloc_custody_set_stdio_sink(sink: *const c_void);
    pub fn morloc_custody_stop_all(status: u8);
    pub fn morloc_daemon_begin_recovery() -> bool;
    pub fn morloc_daemon_end_recovery();
    pub fn morloc_daemon_fail();
    pub fn morloc_daemon_is_shutting_down() -> bool;
    pub fn morloc_daemon_remove_endpoints();
    pub fn morloc_daemon_wait_for_requests(timeout_ms: u64) -> bool;
    pub fn morloc_daemon_worker_panicked() -> bool;
    pub fn morloc_eval(
        expr: *mut c_void,
        return_schema: *const CSchema,
        arg_voidstar: *const *mut u8,
        arg_schemas: *const *const CSchema,
        nargs: usize,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn morloc_eval_arena_enter(errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn morloc_eval_arena_exit(handle: *mut c_void);
    pub fn morloc_fork_generation() -> u64;
    pub fn morloc_hostname(buf: *mut c_char, len: usize) -> usize;
    pub fn morloc_install_panic_hook(exit: Option<extern "C" fn() -> !>);
    pub fn morloc_install_crash_handler(
        lang: *const c_char,
        current_frame: Option<unsafe extern "C" fn(*mut usize) -> *const c_char>,
    );
    pub fn morloc_lifeline_adopt() -> i32;
    pub fn morloc_lifeline_child_env(read_fd: *mut i32) -> *const c_char;
    pub fn morloc_lifeline_guard();
    pub fn morloc_note_child_exit(pid: libc::c_int, status: libc::c_int);
    pub fn morloc_packet_size(packet: *const u8, errmsg: *mut *mut c_char) -> usize;
    pub fn morloc_reaped_sequence() -> u64;
    pub fn morloc_reclaim_all();
    pub fn morloc_refuse_new_segments();
    pub fn morloc_remove_leases();
    pub fn morloc_run_emit_line(text: *const c_char);
    pub fn morloc_run_finalize(exit_code: i32);
    pub fn morloc_run_id(buf: *mut c_char, len: usize) -> usize;
    pub fn morloc_run_init();
    pub fn morloc_run_record_command(name: *const c_char);
    pub fn morloc_run_record_error(msg: *const c_char);
    pub fn morloc_run_temp_root(run_dir: *const c_char, user_tmpdir: *const c_char) -> *mut c_char;
    pub fn morloc_shm_user_enter() -> *mut c_void;
    pub fn morloc_shm_user_leave(user: *mut c_void);
    pub fn morloc_set_standalone(exit: extern "C" fn(i32) -> !, clean: extern "C" fn());
    pub fn morloc_shretire(errmsg: *mut *mut c_char) -> bool;
    pub fn morloc_start_in_process(config: *const c_void, errmsg: *mut *mut c_char) -> bool;
    pub fn morloc_stop_child_groups();
    pub fn morloc_take_noted_child_exit(pid: libc::c_int, since: u64, status: *mut libc::c_int) -> libc::c_int;
    pub fn morloc_thread_count() -> libc::c_long;
    pub fn morloc_top_level_err(voidstar: *const c_void, schema: *const CSchema) -> *mut c_char;
    pub fn normalize_data_packet_for_output(packet: *const u8, packet_size: usize, compression_level: u8, out_buf: *mut *mut u8, out_size: *mut usize, errmsg: *mut *mut c_char) -> i32;
    pub fn normalize_data_packet_to_fd(
        packet: *const u8,
        packet_size: usize,
        compression_level: u8,
        fd: libc::c_int,
        errmsg: *mut *mut c_char,
    ) -> i64;
    pub fn parse_cli_data_argument(
        dest: *mut u8,
        arg: *const c_void,
        schema: *const CSchema,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn parse_cli_data_argument_group_shaped(
        dest: *mut u8,
        arg: *const c_void,
        schema: *const CSchema,
        source_codes: *const u8,
        form_codes: *const u8,
        list_config_jsons: *const *const c_char,
        n_fields: usize,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn parse_cli_data_argument_list(
        dest: *mut u8,
        args: *const *const c_void,
        n: usize,
        list_schema: *const CSchema,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn parse_cli_data_argument_shaped(
        dest: *mut u8,
        arg: *const c_void,
        schema: *const CSchema,
        source_code: u8,
        form_code: u8,
        list_config_json: *const c_char,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn parse_manifest(text: *const c_char, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn pretty_print_voidstar(
        voidstar: *const c_void,
        schema: *const CSchema,
        writer: *const c_char,
        keep_null: bool,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn print_arrow_as_json(data: *const c_void, errmsg: *mut *mut c_char) -> i32;
    pub fn print_arrow_as_jsonl(data: *const c_void, errmsg: *mut *mut c_char) -> i32;
    pub fn print_arrow_as_table(data: *const c_void, errmsg: *mut *mut c_char) -> i32;
    pub fn print_morloc_data_packet(packet: *const u8, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32;
    pub fn print_voidstar(
        voidstar: *const c_void,
        schema: *const CSchema,
        writer: *const c_char,
        keep_null: bool,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn print_voidstar_jsonl(data: *const c_void, schema: *const CSchema, writer: *const c_char, errmsg: *mut *mut c_char) -> i32;
    pub fn print_voidstar_raw(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32;
    pub fn print_voidstar_raw_batches(data: *const c_void, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32;
    pub fn read_binary_file(filename: *const c_char, file_size: *mut usize, errmsg: *mut *mut c_char) -> *mut u8;
    pub fn rel2abs(ptr: RelPtr, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn router_forward(
        router: *mut c_void,
        program: *const c_char,
        request: *mut c_void,
        errmsg: *mut *mut c_char,
    ) -> *mut DaemonResponse;
    pub fn router_init_explicit(
        exe_path: *const c_char,
        names: *const *const c_char,
        n_names: usize,
        errmsg: *mut *mut c_char,
    ) -> *mut c_void;
    pub fn router_terminate_children(router: *mut c_void);
    pub fn send_and_receive_over_socket(
        socket_path: *const c_char,
        packet: *const u8,
        errmsg: *mut *mut c_char,
    ) -> *mut u8;
    pub fn shclose(errmsg: *mut *mut c_char) -> bool;
    pub fn shfree(ptr: *mut c_void, errmsg: *mut *mut c_char) -> bool;
    pub fn shinit(basename: *const c_char, shm_size: usize, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn shm_set_fallback_dir(dir: *const c_char);
    pub fn shmalloc(size: usize, errmsg: *mut *mut c_char) -> *mut c_void;
    pub fn stream_registry_init(errmsg: *mut *mut c_char) -> usize;
    pub fn voidstar_to_written_json(
        voidstar: *const c_void,
        schema: *const CSchema,
        writer: *const c_char,
        errmsg: *mut *mut c_char,
    ) -> *mut c_char;
    pub fn write_arrow_ipc_to_buffer(
        header: *const c_void,
        out_buf: *mut *mut u8,
        out_len: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn write_csv_to_buffer(
        header: *const c_void,
        delimiter: u8,
        out_buf: *mut *mut u8,
        out_len: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn write_parquet_to_buffer(
        header: *const c_void,
        out_buf: *mut *mut u8,
        out_len: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
    pub fn write_rows_csv_to_buffer(
        data: *const c_void,
        schema: *const CSchema,
        delimiter: u8,
        out_buf: *mut *mut u8,
        out_len: *mut usize,
        errmsg: *mut *mut c_char,
    ) -> i32;
}
