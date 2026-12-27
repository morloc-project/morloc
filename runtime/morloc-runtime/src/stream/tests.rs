use super::*;
use crate::test_support::{write_json_batch, TempDir};

// SLOT-33: the level a stdout stream is written at is the one the nexus
// recorded in the registry for its output; none recorded means the
// `@write` level.
#[test]
fn a_stdout_stream_takes_the_level_the_nexus_recorded() {
    let _shm = crate::own_test_registry();
    registry_bootstrap().unwrap();
    set_stdout_level(None).unwrap();
    let unset = stdio_compression_override();
    set_stdout_level(Some(0)).unwrap();
    let zero = stdio_compression_override();
    set_stdout_level(Some(3)).unwrap();
    let three = stdio_compression_override();
    set_stdout_level(Some(0)).unwrap();
    let stdout = written_level(true, STDIO_KIND_STDOUT, 5);
    let stderr = written_level(true, STDIO_KIND_STDERR, 5);
    let file = written_level(false, 0, 5);
    let out_of_range = set_stdout_level(Some(40)).is_err();
    set_stdout_level(None).unwrap();
    let stdout_unset = written_level(true, STDIO_KIND_STDOUT, 5);
    assert_eq!(unset, None);
    assert_eq!(zero, Some(0));
    assert_eq!(three, Some(3));
    assert_eq!(stdout, 0, "a stdout batch ignored the recorded level");
    assert_eq!(stderr, 5, "a stderr batch took the stdout level");
    assert_eq!(file, 5, "a file stream took the stdout level");
    assert!(out_of_range, "a level out of range was recorded");
    assert_eq!(stdout_unset, 5, "an unrecorded level did not leave the @write level");
}

// A slot's path/schema/index/buffer blocks belong to the registry.
// Their lifetime is the slot's, which spans dispatches and can be
// shared across processes, so allocating them while an eval arena
// is active must not enroll them in that arena. If it does, arena
// scope exit frees blocks the registry still owns and the eventual
// slot release frees them a second time.
#[test]
fn arena_scope_exit_leaves_slot_blocks_owned() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("arena_slot_test");
    let path = dir.join("arena_slot.idx");

    let schema_str = "au4";

    let handle = {
        let _arena = crate::eval_arena::enter().unwrap();
        open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root(&schema_str))
            .unwrap()
    };

    let (_gen, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).expect("slot index in range");
    for (field, rel) in [
        ("file_path", slot.file_path.get()),
        ("schema_str", slot.schema_str.get()),
        ("subpacket_entries", slot.subpacket_entries.get()),
        ("write_buffer", slot.write_buffer.get()),
    ] {
        if rel == shm_types_crate::RELNULL {
            continue;
        }
        let abs = crate::shm::rel2abs(rel).expect("slot relptr resolves");
        let rc = unsafe { crate::shm::reference_count(abs) };
        assert!(
            matches!(rc, Some(c) if c > 0),
            "slot {} block was released while the slot still owns it (refcount {:?})",
            field, rc,
        );
    }

    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
}

/// Build a minimal valid STREAM_PACKET file (no sub-packets) and
/// confirm open_ifile + close_handle round-trip.
#[test]
fn open_close_empty_stream_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test");
    let path = dir.join("empty.idx");

    // Create a canonical empty CLOSED stream by opening a file-backed
    // OStream and closing it with no writes -- the writer emits the
    // header plus an empty final footer. A cleanly-closed empty stream
    // opens as an IFile; a footerless (header-only) file would
    // correctly be rejected, since random access needs the footer's
    // sub-packet index.
    let schema_str = "au4";
    let out = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root(&schema_str))
        .unwrap();
    close_handle(out).unwrap();

    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert!(handle > 0);
    let kind = handle_kind(handle).unwrap();
    assert_eq!(kind, MLC_KIND_IFILE);
    close_handle(handle).unwrap();

    // Re-close is an error.
    assert!(close_handle(handle).is_err());

    let _ = std::fs::remove_file(&path);
}

// FMT-12
#[test]
fn concat_supports_in_place_append() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("inplace");
    let a = dir.join("a.idx");
    let b = dir.join("b.idx");
    write_int_stream(&a, &[&[1, 2, 3]]);
    write_int_stream(&b, &[&[4, 5]]);

    // Merging a file into itself is the obvious way to append a batch
    // to a log, and it must not consume the file it is reading.
    concat_files(
        &[a.to_str().unwrap(), b.to_str().unwrap()],
        a.to_str().unwrap(),
    )
    .expect("a destination that is also a source must be supported");
    assert_eq!(stream_len(&a), 5);
}

#[test]
fn concat_refuses_a_source_without_a_final_footer() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("temp_footer");
    let a = dir.join("a.idx");
    let d = dir.join("d.idx");
    let mut bytes = make_stream_header_block(&crate::test_support::root("ai8")).unwrap();
    for values in [&[1i64, 2][..], &[3i64][..]] {
        bytes.extend_from_slice(&build_int_voidstar_subpacket(values));
    }
    let mut diag = TStreamDiag::new();
    diag.subpacket_count = 2;
    diag.element_count = 3;
    bytes.extend_from_slice(&morloc_runtime_types::packet::make_temp_footer_packet(&diag));
    std::fs::write(&a, bytes).unwrap();

    let msg = concat_files(&[a.to_str().unwrap()], d.to_str().unwrap()).unwrap_err().to_string();
    assert!(msg.contains("not cleanly closed"), "{msg}");
    assert!(!d.exists());
}

fn write_int_stream_ending(path: &std::path::Path, subs: &[&[i64]], status: Option<u8>) {
    let mut bytes = make_stream_header_block(&crate::test_support::root("ai8")).unwrap();
    let mut entries = Vec::new();
    let mut total = 0u64;
    for values in subs {
        entries.push(morloc_runtime_types::packet::SubpacketEntry {
            offset: bytes.len() as u64,
            elem_count: values.len() as u64,
        });
        bytes.extend_from_slice(&build_int_voidstar_subpacket(values));
        total += values.len() as u64;
    }
    if let Some(status) = status {
        let mut diag = TStreamDiag::new();
        diag.subpacket_count = subs.len() as u64;
        diag.element_count = total;
        bytes.extend_from_slice(&make_final_footer_packet(&diag, &entries, status).unwrap());
    }
    std::fs::write(path, bytes).unwrap();
}

fn footer_status_of(path: &std::path::Path) -> u8 {
    let (mp, sz) = mmap_file_readonly(path.to_str().unwrap()).unwrap();
    let footer = try_read_footer(mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
    footer.unwrap().expect("a final footer").footer_status
}

// SLOT-29
#[test]
fn a_failed_file_is_refused_at_every_open() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("failed_open");
    let a = dir.join("a.idx");
    write_int_stream_ending(&a, &[&[1, 2], &[3]], Some(morloc_runtime_types::packet::FOOTER_STATUS_FAILED));
    let p = a.to_str().unwrap();
    assert!(open_istream(p).is_err(), "an IStream opened a FAILED file");
    assert!(open_ifile(p).is_err(), "an IFile opened a FAILED file");
    assert!(shared_load_stream_file_as_array(p, None).is_err(), "@load read a FAILED file");
}

// SLOT-29, SLOT-31
#[test]
fn a_file_with_no_footer_reads_its_complete_batches_as_an_istream_only() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("no_footer_open");
    let a = dir.join("a.idx");
    write_int_stream_ending(&a, &[&[1, 2], &[3]], None);
    let p = a.to_str().unwrap();
    let h = open_istream(p).expect("an IStream reads a file still being written");
    close_handle(h).unwrap();
    let arr = shared_load_stream_file_as_array(p, None).unwrap();
    assert_eq!(unsafe { (*(arr as *const shm_types_crate::Array)).size }, 3, "@load dropped batches");
    shm::shfree(arr).unwrap();
    let e = open_ifile(p).expect_err("an IFile opened a file with no footer");
    assert!(format!("{e:?}").contains("no final footer"), "{e:?}");
}

// FMT-10
#[test]
fn a_recovered_ifile_of_the_stage_output_is_the_programs_own() {
    let root = TempDir::new("recovered_stage");
    let code = crate::test_support::rerun(
        crate::test_support::child_test!(child_opens_the_stage_output_recovered),
        &[(morloc_runtime_types::env::TMPDIR.name, root.to_str().unwrap())],
    );
    assert_eq!(code, 0);
}

#[test]
#[ignore]
fn child_opens_the_stage_output_recovered() {
    use std::os::unix::fs::PermissionsExt;
    if !crate::test_support::is_test_child() {
        return;
    }
    let _shm = crate::own_test_registry();
    let root = morloc_runtime_types::env::TMPDIR.get().unwrap();
    let dir = root.join("morloc-stage-rec001");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o700)).unwrap();
    let saved = dir.join("stream.pkt");
    write_int_stream_ending(&saved, &[&[1, 2], &[3]], None);
    std::fs::set_permissions(&saved, std::fs::Permissions::from_mode(0o600)).unwrap();
    let p = saved.to_str().unwrap();
    let trusted = crate::origin::trust_stage_file(p);
    let h = shared_open_ifile_recovered(p, &[], &[], 0).unwrap();
    let own = with_process_local_slot(h, |local, slot| {
        Ok(local.origin == crate::origin::Origin::Program && slot.program_file.get() == 1)
    })
    .unwrap();
    close_handle(h).unwrap();
    unsafe { libc::_exit(if trusted && own { 0 } else { 1 }) };
}

// SLOT-29
#[test]
fn closed_paused_and_repaired_files_open() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("good_ends");
    for (name, status) in [
        ("c.idx", morloc_runtime_types::packet::FOOTER_STATUS_CLOSED),
        ("p.idx", morloc_runtime_types::packet::FOOTER_STATUS_PAUSED),
        ("r.idx", morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED),
    ] {
        let f = dir.join(name);
        write_int_stream_ending(&f, &[&[1, 2], &[3]], Some(status));
        let p = f.to_str().unwrap();
        let h = open_istream(p).unwrap_or_else(|e| panic!("{name}: {e}"));
        close_handle(h).unwrap();
        assert_eq!(stream_len(&f), 3, "{name}");
        assert!(shared_load_stream_file_as_array(p, None).is_ok(), "{name}");
    }
}

// SLOT-30
#[test]
fn concat_refuses_a_failed_source_and_carries_a_repaired_one() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("statuses");
    let closed = dir.join("c.idx");
    let failed = dir.join("f.idx");
    let repaired = dir.join("r.idx");
    write_int_stream_ending(&closed, &[&[1]], Some(morloc_runtime_types::packet::FOOTER_STATUS_CLOSED));
    write_int_stream_ending(&failed, &[&[2]], Some(morloc_runtime_types::packet::FOOTER_STATUS_FAILED));
    write_int_stream_ending(&repaired, &[&[3]], Some(morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED));

    let d1 = dir.join("d1.idx");
    assert!(concat_files(&[closed.to_str().unwrap(), failed.to_str().unwrap()], d1.to_str().unwrap()).is_err());
    assert!(!d1.exists());

    let d2 = dir.join("d2.idx");
    concat_files(&[closed.to_str().unwrap(), repaired.to_str().unwrap()], d2.to_str().unwrap()).unwrap();
    assert_eq!(footer_status_of(&d2), morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED);

    let d3 = dir.join("d3.idx");
    concat_files(&[closed.to_str().unwrap(), closed.to_str().unwrap()], d3.to_str().unwrap()).unwrap();
    assert_eq!(footer_status_of(&d3), morloc_runtime_types::packet::FOOTER_STATUS_CLOSED);
}

// SLOT-30
#[test]
fn append_refuses_a_failed_or_repaired_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_statuses");
    for (name, status) in [
        ("f.idx", morloc_runtime_types::packet::FOOTER_STATUS_FAILED),
        ("r.idx", morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED),
    ] {
        let f = dir.join(name);
        write_int_stream_ending(&f, &[&[1, 2]], Some(status));
        let before = std::fs::read(&f).unwrap();
        let schema = {
            let (mp, sz) = mmap_file_readonly(f.to_str().unwrap()).unwrap();
            let parsed = parse_stream_file(f.to_str().unwrap(), mp, sz).unwrap();
            unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
            parsed.root
        };
        assert!(append_to_path(f.to_str().unwrap(), &schema).is_err(), "{name} was appended to");
        assert_eq!(std::fs::read(&f).unwrap(), before, "{name} changed");
    }
}

// SLOT-30
#[test]
fn append_refuses_a_file_cut_inside_or_after_a_batch() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_cut");
    let whole = dir.join("whole.idx");
    write_int_stream(&whole, &[&[1, 2, 3], &[4, 5, 6]]);
    let bytes = std::fs::read(&whole).unwrap();
    let (body_start, second, end) = {
        let p = whole.to_str().unwrap();
        let (mp, sz) = mmap_file_readonly(p).unwrap();
        let parsed = parse_stream_file(p, mp, sz).unwrap();
        unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
        (parsed.body_start as usize, parsed.subpacket_entries[1].offset as usize, parsed.data_end as usize)
    };
    let root = crate::test_support::root("ai8");
    for cut in [body_start + 5, second, second + 40, end, end + 9] {
        let f = dir.join("cut.idx");
        std::fs::write(&f, &bytes[..cut]).unwrap();
        let e = append_to_path(f.to_str().unwrap(), &root).expect_err("a cut file was appended to");
        assert!(cut < second || e.to_string().contains("no footer"), "{cut}: {e}");
        assert_eq!(std::fs::read(&f).unwrap(), &bytes[..cut], "a refused append changed the file");
    }
    let f = dir.join("header.idx");
    std::fs::write(&f, &bytes[..body_start]).unwrap();
    close_handle(append_to_path(f.to_str().unwrap(), &root).unwrap()).unwrap();
}

#[test]
fn concat_preserves_dest_on_missing_source() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("missing");
    let good = dir.join("good.idx");
    let dest = dir.join("dest.idx");
    write_int_stream(&good, &[&[1, 2, 3]]);
    write_int_stream(&dest, &[&[9, 9, 9, 9]]);

    // A merge that cannot run must leave the destination alone; it is
    // a file the user asked to merge into, not scratch space.
    let missing = dir.join("not-here.idx");
    assert!(
        concat_files(
            &[good.to_str().unwrap(), missing.to_str().unwrap()],
            dest.to_str().unwrap(),
        )
        .is_err(),
        "a missing source must be an error",
    );
    assert!(dest.exists(), "the destination must survive a failed merge");
    assert_eq!(stream_len(&dest), 4);
}

#[test]
fn concat_preserves_dest_on_schema_mismatch() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("schema");
    let ints = dir.join("ints.idx");
    let other = dir.join("other.idx");
    let dest = dir.join("dest.idx");
    write_int_stream(&ints, &[&[1, 2]]);
    std::fs::write(
        &other,
        build_stream_file(
            "i4",
            &[&[3, 4]],
        ),
    )
    .unwrap();
    write_int_stream(&dest, &[&[7, 7, 7]]);

    assert!(
        concat_files(
            &[ints.to_str().unwrap(), other.to_str().unwrap()],
            dest.to_str().unwrap(),
        )
        .is_err(),
        "sources disagreeing on element type must be an error",
    );
    assert!(dest.exists(), "the destination must survive a failed merge");
    assert_eq!(stream_len(&dest), 3);
}

#[test]
fn concat_leaves_no_temp_on_failure() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("temps");
    let good = dir.join("good.idx");
    let dest = dir.join("dest.idx");
    write_int_stream(&good, &[&[1]]);
    write_int_stream(&dest, &[&[2]]);

    let missing = dir.join("not-here.idx");
    let _ = concat_files(
        &[good.to_str().unwrap(), missing.to_str().unwrap()],
        dest.to_str().unwrap(),
    );

    // Building beside the destination is only safe if the scaffolding
    // is removed when the build does not finish.
    let strays: Vec<String> = std::fs::read_dir(&dir)
        .unwrap()
        .flatten()
        .map(|e| e.file_name().to_string_lossy().into_owned())
        .filter(|n| n.contains(".tmp."))
        .collect();
    assert!(strays.is_empty(), "left behind: {:?}", strays);
}

#[test]
// SLOT-10, SHM-8: an opener holds neither the file's lock nor a counted
// reference, so an open stream does not keep it from retiring.
fn an_open_output_stream_does_not_keep_its_opener_from_retiring() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("retire_lock");
    let p = dir.join("out.idx").to_str().unwrap().to_string();
    let q = p.clone();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(move || {
        let h = open_ostream_with_schema(&q, &crate::test_support::root("ai4")).unwrap();
        let schema = parse_schema("ai4").unwrap();
        write_json_batch(h, &schema, "[1,2,3]", crate::compression::CompressionLevel::NONE);
        let open = morloc_retire_blockers() == 0;
        if !open {
            eprintln!("open: {} blockers", morloc_retire_blockers());
        }
        close_handle(h).unwrap();
        open
    }));
}

#[test]
fn a_closed_output_stream_leaves_no_reference_counted_to_its_process() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("held_refs");
    let p = dir.join("out.idx").to_str().unwrap().to_string();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(move || {
        let schema = parse_schema("ai4").unwrap();
        let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
        for _ in 0..3 {
            write_json_batch(h, &schema, "[1,2,3]", crate::compression::CompressionLevel::NONE);
        }
        close_handle(h).unwrap();
        let held = crate::shm::held_references();
        if held != 0 {
            eprintln!("a closed output stream left {held} references counted");
        }
        held == 0
    }));
}

fn write_int_stream(path: &std::path::Path, subs: &[&[i64]]) {
    std::fs::write(path, build_stream_file("i8", subs)).unwrap();
}

fn stream_len(path: &std::path::Path) -> u64 {
    let h = open_ifile(path.to_str().unwrap()).unwrap();
    let n = handle_length(h).unwrap();
    close_handle(h).unwrap();
    n
}

#[test]
fn append_creates_an_absent_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_create_test");
    let schema = "ai4";

    // Appending to a path that does not exist yet starts the file.
    // Without this an append-only log has no way to begin except by
    // falling back to an open, which truncates.
    let fresh = dir.join("fresh.idx");
    let f = fresh.to_str().unwrap();
    let _ = std::fs::remove_file(f);
    let h = append_to_path(f, &crate::test_support::root(schema))
        .expect("append must create a file that is not there yet");
    close_handle(h).unwrap();

    // What it created is a stream file the ordinary readers accept.
    let (mp, sz) = mmap_file_readonly(f).unwrap();
    let parsed = parse_stream_file(f, mp, sz).unwrap();
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize); }
    assert_eq!(parsed.root.text(), schema);
    assert_eq!(parsed.element_count, 0);

    // A second append opens the file it just made, rather than
    // creating it again.
    let h2 = append_to_path(f, &crate::test_support::root(schema)).expect("second append");
    close_handle(h2).unwrap();

    let _ = std::fs::remove_file(f);
}

/// Fork a child that holds every descriptor it inherited until
/// `release_forked_holder`. Returns the child's pid and the pipe end
/// that releases it.
fn fork_holder() -> (libc::pid_t, libc::c_int) {
    let mut fds = [0 as libc::c_int; 2];
    assert_eq!(unsafe { morloc_runtime_types::fd::pipe(fds.as_mut_ptr()) }, 0);
    let pid = unsafe { libc::fork() };
    assert!(pid >= 0);
    if pid == 0 {
        unsafe {
            libc::close(fds[1]);
            let mut b = 0u8;
            libc::read(fds[0], &mut b as *mut u8 as *mut libc::c_void, 1);
            libc::_exit(0);
        }
    }
    unsafe { libc::close(fds[0]); }
    (pid, fds[1])
}

fn release_forked_holder((pid, release): (libc::pid_t, libc::c_int)) {
    unsafe { libc::close(release) };
    crate::test_support::wait_status(pid);
}

fn has_local_slot(handle: i64) -> bool {
    PROCESS_LOCAL_SLOTS.lock().as_ref().is_some_and(|m| m.get(&handle).is_some_and(|s| !s.idle.is_empty()))
}

#[test]
fn a_readers_slot_for_a_stream_another_process_closed_is_released() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stale_reader");
    let p = dir.join("in.idx").to_str().unwrap().to_string();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(move || {
        // The stream is written elsewhere, so this process only reads:
        // only a dispatch end can drop its slot.
        crate::test_support::fork_child(60, || {
            let w = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
            for _ in 0..3 {
                write_json_batch(w, &parse_schema("ai4").unwrap(), "[1,2,3]", crate::compression::CompressionLevel::NONE);
            }
            close_handle(w).is_ok()
        })
        .wait();
        let r = open_istream(&p).unwrap();
        if let Some(frame) = shared_next_frame(r).unwrap() {
            crate::shm::shfree(frame).unwrap();
        }
        let had = has_local_slot(r);
        crate::test_support::fork_child(60, || close_handle(r).is_ok()).wait();
        let (id, prev) = crate::intrinsics::begin_dispatch();
        crate::intrinsics::end_dispatch(id, prev);
        let released = !has_local_slot(r);
        let held = crate::shm::held_references();
        if !(had && released && held == 0) {
            eprintln!("slot before {had}, released {released}, references held {held}");
        }
        had && released && held == 0
    }));
}

#[test]
fn a_forked_child_does_not_keep_a_finished_stream_locked() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("fork_lock");
    let schema = "ai4";

    // A child forked while a stream is open shares the descriptor that
    // holds its lock. Ending the stream must free the path anyway, or
    // a pool whose user code forked workers could never reopen it.
    type End = fn(i64) -> Result<(), MorlocError>;
    type Reopen = fn(&str, &Arc<SchemaRoot>) -> Result<i64, MorlocError>;
    let ends: [(&str, End, Reopen); 2] = [
        ("close", close_handle, append_to_path),
        ("discard", shared_discard_handle, open_ostream_with_schema),
    ];
    for (name, end, reopen) in ends {
        let path = dir.join(format!("{name}.idx"));
        let p = path.to_str().unwrap();
        let h = open_ostream_with_schema(p, &crate::test_support::root(schema)).unwrap();
        let holder = fork_holder();
        end(h).unwrap();
        let again = reopen(p, &crate::test_support::root(schema));
        release_forked_holder(holder);
        let h2 = again.unwrap_or_else(|e| {
            panic!("reopen after {name} while a forked child lives: {e:?}")
        });
        close_handle(h2).unwrap();
    }
}

#[test]
fn first_uses_on_two_threads_build_one_registry() {
    use std::sync::atomic::{AtomicBool, Ordering};
    static AT_GAP: AtomicBool = AtomicBool::new(false);
    static RESUME: AtomicBool = AtomicBool::new(false);
    let _shm = crate::own_test_registry();
    registry_teardown();
    registry_reopen();
    AT_GAP.store(false, Ordering::SeqCst);
    RESUME.store(false, Ordering::SeqCst);
    let hook = crate::test_support::arm(&BOOTSTRAP_GAP_HOOK, || {
        if std::thread::current().name() == Some("first-user") {
            AT_GAP.store(true, Ordering::SeqCst);
            while !RESUME.load(Ordering::SeqCst) {
                std::thread::yield_now();
            }
        }
    });
    let first = std::thread::Builder::new()
        .name("first-user".into())
        .spawn(registry_bootstrap)
        .unwrap();
    while !AT_GAP.load(Ordering::SeqCst) {
        std::thread::yield_now();
    }
    registry_bootstrap().unwrap();
    let base = REGISTRY_BASE.load(Ordering::SeqCst);
    RESUME.store(true, Ordering::SeqCst);
    first.join().unwrap().unwrap();
    drop(hook);
    let still_mapped = unsafe { libc::msync(base as *mut libc::c_void, 4096, libc::MS_ASYNC) } == 0;
    let published = REGISTRY_BASE.load(Ordering::SeqCst);
    assert!(still_mapped, "a second first use unmapped the registry the first one published");
    assert_eq!(published, base, "the published registry changed under a thread using it");
}

#[test]
fn a_forked_child_leaves_its_parents_cached_reads_alone() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("fork_cache");
    let path = dir.join("z.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    let list = parse_schema("ai8").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    for json in ["[1, 2, 3]", "[4, 5]"] {
        write_json_batch(w, &list, json, level);
        shared_flush_buffer(w).unwrap();
    }
    close_handle(w).unwrap();
    drop(_depth);

    static HANDLE: std::sync::atomic::AtomicI64 = std::sync::atomic::AtomicI64::new(0);
    let f = open_ifile(&p).unwrap();
    HANDLE.store(f, std::sync::atomic::Ordering::SeqCst);
    let read = |i: i64| -> i64 {
        let ptr = ifile_bracket_index(f, i).unwrap();
        let v = unsafe { *(ptr as *const i64) };
        shm::shfree(ptr).unwrap();
        v
    };
    assert_eq!(read(0), 1);

    let status = crate::test_support::fork_child(60, || {
        let h = HANDLE.load(std::sync::atomic::Ordering::SeqCst);
        let ptr = ifile_bracket_index(h, 3).unwrap();
        shm::shfree(ptr).unwrap();
        true
    })
    .wait();
    assert_eq!(status, 0, "child failed");

    let ptr = ifile_bracket_index(f, 1)
        .unwrap_or_else(|e| panic!("parent's cached read after the child ran: {e:?}"));
    let v = unsafe { *(ptr as *const i64) };
    shm::shfree(ptr).unwrap();
    assert_eq!(v, 2);
    close_handle(f).unwrap();
}

#[cfg(target_os = "linux")]
#[test]
fn a_descendant_with_its_ancestors_pid_ignores_the_ancestors_in_use_marks() {
    use std::sync::mpsc::channel;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("pid_collision");
    let p = dir.join("log.idx").to_str().unwrap().to_string();
    let ran = crate::test_support::as_pid_one(move || {
        let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
        let (inside_tx, inside_rx) = channel::<()>();
        let (done_tx, done_rx) = channel::<()>();
        let first = std::thread::spawn(move || {
            with_process_local_slot(h, |_, _| {
                inside_tx.send(()).unwrap();
                done_rx.recv().unwrap();
                Ok(())
            })
            .unwrap();
        });
        inside_rx.recv().unwrap();
        let claimed = crate::test_support::in_a_descendant_with_the_same_pid(move || {
            with_process_local_slot(h, |_, _| Ok(())).is_ok()
        });
        done_tx.send(()).unwrap();
        first.join().unwrap();
        claimed
    });
    // SLOT-10: the child, in a pid namespace of its own, cannot close the
    // stream through this process, which hosts its writer.
    crate::custody::stop_before_unmap();
    assert_ne!(ran, Some(false), "a descendant sharing its ancestor's pid waited on its ancestor's thread");
}

static GAP_SLOT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
static AT_GAP: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
static RESUME: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

fn pause_at_gap(slot: &RegistrySlot) {
    use std::sync::atomic::Ordering;
    if slot as *const RegistrySlot as usize != GAP_SLOT.load(Ordering::SeqCst) {
        return;
    }
    AT_GAP.store(true, Ordering::SeqCst);
    while !RESUME.load(Ordering::SeqCst) {
        std::thread::yield_now();
    }
}

fn arm_gap(h: i64) {
    use std::sync::atomic::Ordering;
    GAP_SLOT.store(slot_ref(unpack_handle(h).1).unwrap() as *const RegistrySlot as usize, Ordering::SeqCst);
    AT_GAP.store(false, Ordering::SeqCst);
    RESUME.store(false, Ordering::SeqCst);
}

fn wait_at_gap() {
    while !AT_GAP.load(std::sync::atomic::Ordering::SeqCst) {
        std::thread::yield_now();
    }
}

#[test]
fn a_read_during_a_release_never_accepts_the_cleared_slot() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("release_gap");
    let p = dir.join("r.idx").to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
    let before = handle_kind(h).unwrap();
    arm_gap(h);
    let hook = crate::test_support::arm(&RELEASE_GAP_HOOK, pause_at_gap);
    let closer = std::thread::spawn(move || close_handle(h));
    wait_at_gap();
    let during = handle_kind(h);
    RESUME.store(true, std::sync::atomic::Ordering::SeqCst);
    let _ = closer.join().unwrap();
    drop(hook);
    assert!(during.is_err(), "a read during the release accepted {during:?} (the slot held {before} before)");
}

#[test]
fn a_read_overlapping_a_release_reports_the_handle_stale() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("read_gap");
    let p = dir.join("r.idx").to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
    arm_gap(h);
    let hook = crate::test_support::arm(&READ_GAP_HOOK, pause_at_gap);
    let reader = std::thread::spawn(move || handle_kind(h));
    wait_at_gap();
    drop(hook);
    close_handle(h).unwrap();
    RESUME.store(true, std::sync::atomic::Ordering::SeqCst);
    let read = reader.join().unwrap();
    assert!(read.is_err(), "a read that overlapped a release accepted {read:?}");
}

#[test]
fn a_stream_used_by_two_threads_stays_locked() {
    use std::sync::mpsc::channel;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("two_threads");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();

    // One thread is inside an operation on the stream when a second
    // starts one. However the two finish, this process must keep the
    // descriptor that holds the lock while the stream is open.
    let (inside_tx, inside_rx) = channel::<()>();
    let (trying_tx, trying_rx) = channel::<()>();
    let (done_tx, done_rx) = channel::<()>();
    let first = std::thread::spawn(move || {
        with_process_local_slot(h, |_, _| {
            inside_tx.send(()).unwrap();
            trying_rx.recv().unwrap();
            std::thread::sleep(std::time::Duration::from_millis(100));
            Ok(())
        })
        .unwrap();
        done_tx.send(()).unwrap();
    });
    inside_rx.recv().unwrap();
    trying_tx.send(()).unwrap();
    with_process_local_slot(h, |_, _| {
        done_rx
            .recv_timeout(std::time::Duration::from_secs(10))
            .expect("the first operation never finished");
        Ok(())
    })
    .unwrap();
    first.join().unwrap();

    let c_path = std::ffi::CString::new(p.as_str()).unwrap();
    let fd = unsafe { libc::open(c_path.as_ptr(), libc::O_RDWR | libc::O_CLOEXEC) };
    assert!(fd >= 0);
    let rc = unsafe { libc::flock(fd, libc::LOCK_EX | libc::LOCK_NB) };
    unsafe { libc::close(fd); }
    assert_ne!(rc, 0, "an open stream's path could be locked by another writer");
    close_handle(h).unwrap();
}

// An Int stream mixing inline values and multi-limb ones reads back as
// written, whichever way each element was buffered.
#[test]
fn int_elements_of_every_size_round_trip_through_a_stream() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("int_round_trip");
    let path = dir.join("ints.idx");
    let p = path.to_str().unwrap().to_string();
    let json = "[0,1,-1,9223372036854775807,-9223372036854775808,123456789012345678901234567890,-98765432109876543210987654321,42]";
    let schema = parse_schema("aj").unwrap();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("aj")).unwrap();
    for level in [3u8, 3] {
        write_json_batch(h, &schema, json, crate::compression::CompressionLevel::from_u8(level).unwrap());
        shared_flush_buffer(h).unwrap();
    }
    close_handle(h).unwrap();
    let r = open_istream(&p).unwrap();
    let mut frames = Vec::new();
    while let Some(f) = shared_next_frame(r).unwrap() {
        frames.push(crate::json::voidstar_to_json_string(f, &schema).unwrap());
        shm::shfree(f).unwrap();
    }
    let _ = close_handle(r);
    assert_eq!(frames, vec![json.to_string(), json.to_string()]);
}

// The cache bound is the handle's, however many of its slots read at once.
#[test]
fn threads_reading_one_file_share_its_cache_bound() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("cache_bound");
    let path = dir.join("in.idx");
    let p = path.to_str().unwrap().to_string();
    let schema = parse_schema("ai4").unwrap();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
    let batch = format!("[{}]", (0..4096).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    for _ in 0..16 {
        write_json_batch(h, &schema, &batch, crate::compression::CompressionLevel::from_u8(3).unwrap());
        shared_flush_buffer(h).unwrap();
    }
    close_handle(h).unwrap();
    const CAP: u64 = 3 * (16 + 4096 * 4);
    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(CAP as u64);
    let f = open_ifile(&p).unwrap();
    let workers: Vec<_> = (0..4u64)
        .map(|k| {
            std::thread::spawn(move || {
                for r in 0..200u64 {
                    let i = ((r * 7919 + k * 104729) % (16 * 4096)) as i64;
                    let arg = [crate::intrinsics::IFileWalkArg::opt(Some(i))];
                    let x = ifile_walk(f, ".[]", &arg).unwrap();
                    let got = unsafe { *(x as *const i32) } as i64;
                    shm::shfree(x).unwrap();
                    assert_eq!(got, i % 4096);
                }
            })
        })
        .collect();
    for w in workers {
        w.join().unwrap();
    }
    let held = PROCESS_LOCAL_SLOTS.lock().as_ref().and_then(|m| m.get(&f).map(|s| s.cache_bytes.load(std::sync::atomic::Ordering::Relaxed)));
    drop(_cache);
    close_handle(f).unwrap();
    let held = held.expect("the handle has slots");
    assert!(held <= CAP, "the handle's caches hold {held} bytes, over its {CAP}");
}

#[test]
fn threads_read_one_input_file_at_once() {
    use std::sync::mpsc::channel;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("parallel_read");
    let path = dir.join("in.idx");
    write_int_stream(&path, &[&[1, 2], &[3, 4]]);
    let h = open_ifile(path.to_str().unwrap()).unwrap();

    // Partitioning an input across threads reads one handle from all
    // of them; each read must not wait for another to finish.
    let (inside_tx, inside_rx) = channel::<()>();
    let (second_tx, second_rx) = channel::<()>();
    let first = std::thread::spawn(move || {
        with_process_local_slot(h, |_, _| {
            inside_tx.send(()).unwrap();
            second_rx
                .recv_timeout(std::time::Duration::from_secs(10))
                .map_err(|_| MorlocError::Other("reads of one file were serialized".into()))
        })
    });
    inside_rx.recv().unwrap();
    with_process_local_slot(h, |_, _| {
        second_tx.send(()).unwrap();
        Ok(())
    })
    .unwrap();
    first.join().unwrap().unwrap();
    close_handle(h).unwrap();
}

/// Run `act` in a child process, which then reports one i64 and waits
/// until released. Returns the child's pid, the value, and the pipe end
/// that releases it.
fn child_reporting(act: impl FnOnce() -> i64) -> (libc::pid_t, i64, libc::c_int) {
    let mut report = [0 as libc::c_int; 2];
    let mut release = [0 as libc::c_int; 2];
    unsafe {
        assert_eq!(morloc_runtime_types::fd::pipe(report.as_mut_ptr()), 0);
        assert_eq!(morloc_runtime_types::fd::pipe(release.as_mut_ptr()), 0);
    }
    let pid = crate::test_support::fork_child(60, || {
        unsafe {
            libc::close(report[0]);
            libc::close(release[1]);
        }
        let v = act().to_le_bytes();
        unsafe {
            libc::write(report[1], v.as_ptr() as *const libc::c_void, 8);
            let mut b = 0u8;
            libc::read(release[0], &mut b as *mut u8 as *mut libc::c_void, 1);
        }
        true
    })
    .pid();
    let mut v = [0u8; 8];
    unsafe {
        libc::close(report[1]);
        libc::close(release[0]);
        assert_eq!(libc::read(report[0], v.as_mut_ptr() as *mut libc::c_void, 8), 8);
        libc::close(report[0]);
    }
    (pid, i64::from_le_bytes(v), release[1])
}

#[test]
fn a_stream_closed_by_another_process_frees_its_path() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("cross_close");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();

    // A handle opened in one pool may be closed in another. The opener
    // is then idle; the path must still be free once the stream ends.
    let q = p.clone();
    let (pid, h, release) = child_reporting(move || {
        open_ostream_with_schema(&q, &crate::test_support::root("ai4")).unwrap()
    });
    let closed = close_handle(h);
    let began = std::time::Instant::now();
    let again = append_to_path(&p, &crate::test_support::root("ai4"));
    let waited = began.elapsed();
    release_forked_holder((pid, release));
    closed.unwrap();
    // The opener is woken, not polled: well under its fallback period.
    assert!(waited < std::time::Duration::from_millis(500), "reopen took {waited:?}");
    let h2 = again.unwrap_or_else(|e| {
        panic!("append after another process closed the stream: {e:?}")
    });
    close_handle(h2).unwrap();
}

/// Open an OStream on `path` in a child process, which then stops, so
/// it can neither write nor release anything. Returns its pid, the
/// handle, and the pipe end that releases it once continued.
fn stopped_opener(path: &str) -> (libc::pid_t, i64, libc::c_int) {
    let q = path.to_string();
    let (pid, h, release) = child_reporting(move || {
        open_ostream_with_schema(&q, &crate::test_support::root("ai4")).unwrap()
    });
    crate::signal_test_child(pid, libc::SIGSTOP);
    let mut status = 0;
    unsafe { libc::waitpid(pid, &mut status, libc::WUNTRACED); }
    (pid, h, release)
}

#[test]
fn a_stream_ended_elsewhere_refuses_writes_and_stays_valid() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ended_writes");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let (pid, h, release) = stopped_opener(&p);

    // Ending the stream must kill its handle at once, even while the
    // opener still holds the file: a write after the footer would
    // report success and be missing from the index.
    close_handle(h).unwrap();
    let list = parse_schema("ai4").unwrap();
    let v = crate::json::read_json_with_schema("[1,2]", &list).unwrap();
    let wrote = write_subpacket(h, crate::compression::CompressionLevel::from_u8(0).unwrap(), v);
    shm::shfree(v).unwrap();
    assert!(wrote.is_err(), "a write after the stream ended succeeded");
    let (mp, sz) = mmap_file_readonly(&p).unwrap();
    let parsed = parse_stream_file(&p, mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize); }
    assert_eq!(parsed.unwrap().element_count, 0);

    crate::signal_test_child(pid, libc::SIGCONT);
    release_forked_holder((pid, release));
}

#[test]
fn an_opener_reopens_a_stream_another_process_ended() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("opener_reopens");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();

    // A pool hands its stream to another, which closes it; the pool
    // then appends to the same file in the same call.
    let (pid, _, release) = child_reporting(move || {
        close_handle(h).unwrap();
        0
    });
    release_forked_holder((pid, release));
    let h2 = append_to_path(&p, &crate::test_support::root("ai4")).expect("append after another process closed");
    close_handle(h2).unwrap();
}

#[test]
fn a_child_of_a_dead_opener_does_not_hold_its_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("orphan_holder");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();

    // The opener forks a long-lived child (user code's worker pool)
    // and then dies. The stream's lock must not outlive the opener in
    // the child, which never asked for it.
    let mut report = [0 as libc::c_int; 2];
    unsafe { assert_eq!(morloc_runtime_types::fd::pipe(report.as_mut_ptr()), 0) };
    let opener = crate::test_support::fork_child(60, || {
        let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
        let worker = unsafe { libc::fork() };
        if worker == 0 {
            unsafe {
                libc::sleep(30);
                libc::_exit(0);
            }
        }
        if worker < 0 {
            unsafe { libc::_exit(5) };
        }
        let mut msg = [0u8; 16];
        msg[..8].copy_from_slice(&h.to_le_bytes());
        msg[8..].copy_from_slice(&(worker as i64).to_le_bytes());
        unsafe {
            libc::write(report[1], msg.as_ptr() as *const libc::c_void, 16);
            loop {
                libc::pause();
            }
        }
    })
    .pid();
    let mut msg = [0u8; 16];
    unsafe {
        libc::close(report[1]);
        assert_eq!(libc::read(report[0], msg.as_mut_ptr() as *mut libc::c_void, 16), 16);
    }
    let h = i64::from_le_bytes(msg[..8].try_into().unwrap());
    let worker = i64::from_le_bytes(msg[8..].try_into().unwrap()) as libc::pid_t;
    crate::signal_test_child(opener, libc::SIGKILL);
    crate::test_support::wait_status(opener);
    let closed = close_handle(h);
    let again = append_to_path(&p, &crate::test_support::root("ai4"));
    crate::signal_test_child(worker, libc::SIGKILL);
    closed.unwrap();
    let h2 = again.expect("append while the dead opener's child lives");
    close_handle(h2).unwrap();
}

#[test]
fn a_stream_whose_opener_awaits_reaping_is_released_at_once() {
    use std::sync::atomic::Ordering;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("zombie_opener");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let q = p.clone();
    let (pid, h, release) = child_reporting(move || {
        open_ostream_with_schema(&q, &crate::test_support::root("ai4")).unwrap()
    });

    // Dead but not yet reaped: nothing can release a slot left for it.
    unsafe {
        crate::signal_test_child(pid, libc::SIGKILL);
        let mut info: libc::siginfo_t = std::mem::zeroed();
        libc::waitid(libc::P_PID, pid as libc::id_t, &mut info, libc::WEXITED | libc::WNOWAIT);
    }
    close_handle(h).unwrap();
    let (_, idx) = unpack_handle(h);
    let state = slot_ref(idx).unwrap().state.load(Ordering::Acquire);
    release_forked_holder((pid, release));
    assert_eq!(state, SLOT_STATE_FREE, "a slot was left for an opener that had exited");
}

#[test]
fn a_replaced_input_file_is_not_read_through_its_old_index() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replaced_input");
    let path = dir.join("in.idx");
    let p = path.to_str().unwrap().to_string();
    write_int_stream(&path, &[&[1, 2], &[3, 4]]);
    let q = p.clone();
    let (pid, h, release) = child_reporting(move || open_ifile(&q).unwrap());

    // Another file renamed over the path after the open: a pool that
    // joins the stream now must not read it with the original's index.
    let other = dir.join("other.idx");
    write_int_stream(&other, &[&[9, 9, 9, 9, 9, 9, 9]]);
    std::fs::rename(&other, &path).unwrap();
    let read = handle_length(h).and_then(|_| shared_stream_layout(h).map(|_| ()));
    release_forked_holder((pid, release));
    close_handle(h).unwrap();
    let e = read.expect_err("a replaced file was read through the original's index");
    assert!(format!("{e:?}").contains("replaced"), "unexpected error: {e:?}");
}

#[test]
fn a_stream_of_a_replaced_input_file_is_refused() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replaced_derive");
    let path = dir.join("in.idx");
    write_int_stream(&path, &[&[1, 2]]);
    let h = open_ifile(path.to_str().unwrap()).unwrap();
    let other = dir.join("other.idx");
    write_int_stream(&other, &[&[7]]);
    std::fs::rename(&other, &path).unwrap();
    let e = derive_istream(h).expect_err("@stream read a file that replaced its input");
    assert!(format!("{e:?}").contains("replaced"), "unexpected error: {e:?}");
    close_handle(h).unwrap();
}

#[test]
fn a_file_being_written_as_a_stream_is_not_replaced() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replace_live");
    let src = dir.join("src.idx");
    write_int_stream(&src, &[&[1, 2]]);
    let dest = dir.join("dest.idx");
    let d = dest.to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&d, &crate::test_support::root("ai4")).unwrap();

    // Renaming another file over a stream's path would leave its
    // writer writing into a file nobody can reach.
    let merged = concat_files(&[src.to_str().unwrap()], &d);
    let written = crate::utility::write_atomic_path(&dest, b"replacement");
    assert!(merged.is_err(), "@concat replaced a file a stream was writing");
    assert!(written.is_err(), "an atomic write replaced a file a stream was writing");
    close_handle(h).unwrap();
    assert_eq!(stream_len(&dest), 0, "the stream's file was replaced");

    // Once the stream is closed the path is an ordinary file again.
    concat_files(&[src.to_str().unwrap()], &d).unwrap();
    assert_eq!(stream_len(&dest), 2);
}

#[test]
fn a_replaced_output_file_is_not_written() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replaced_output");
    let path = dir.join("out.idx");
    let p = path.to_str().unwrap().to_string();
    let q = p.clone();
    let (pid, h, release) = child_reporting(move || {
        open_ostream_with_schema(&q, &crate::test_support::root("ai4")).unwrap()
    });

    // SLOT-10: the stream is written to the file it opened, not to
    // whatever now has its name.
    let other = dir.join("other.bin");
    std::fs::write(&other, b"not a stream").unwrap();
    std::fs::rename(&other, &path).unwrap();
    let list = parse_schema("ai4").unwrap();
    let v = crate::json::read_json_with_schema("[1,2]", &list).unwrap();
    let level = crate::compression::CompressionLevel::from_u8(0).unwrap();
    let wrote = write_subpacket(h, level, v).and_then(|_| shared_flush_buffer(h));
    shm::shfree(v).unwrap();
    let after = std::fs::read(&path).unwrap();
    release_forked_holder((pid, release));
    wrote.unwrap();
    close_handle(h).unwrap();
    assert_eq!(after, b"not a stream", "the replacing file was written");
    assert_eq!(std::fs::read(&path).unwrap(), b"not a stream", "closing wrote the replacing file");
}

fn staging_files(dir: &std::path::Path) -> Vec<String> {
    std::fs::read_dir(dir).unwrap()
        .filter_map(|e| e.ok().map(|e| e.file_name().to_string_lossy().into_owned()))
        .filter(|n| n.contains(".tmp."))
        .collect()
}

#[test]
fn replacements_of_one_path_take_turns() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replace_race");
    let dest = dir.join("v.dat");
    std::fs::write(&dest, b"first").unwrap();
    // Another replacement is between taking the file's lock and renaming
    // its copy over it, as concurrent stores of one cache entry are. This
    // one must wait its turn: renaming now would displace a file it has
    // not locked, which a stream may have just opened.
    let other = crate::utility::ReplaceGuard::take(&dest).unwrap();
    let (tx, rx) = std::sync::mpsc::channel();
    let target = dest.clone();
    std::thread::spawn(move || {
        let _ = tx.send(crate::utility::write_atomic_path(&target, b"second"));
    });
    std::thread::sleep(std::time::Duration::from_millis(100));
    assert!(rx.try_recv().is_err(), "a replacement renamed over a file another held");
    drop(other);
    rx.recv_timeout(std::time::Duration::from_secs(5))
        .expect("the waiting replacement never finished")
        .expect("a replacement was refused because another was in flight");
    assert_eq!(std::fs::read(&dest).unwrap(), b"second");
    assert!(staging_files(&dir).is_empty(), "staging files left: {:?}", staging_files(&dir));
}

#[test]
fn a_replacement_refused_by_a_stream_leaves_no_staging_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("replace_refused");
    let dest = dir.join("v.dat");
    std::fs::write(&dest, b"streaming").unwrap();
    let c_dest = std::ffi::CString::new(dest.to_str().unwrap()).unwrap();
    let fd = unsafe { libc::open(c_dest.as_ptr(), libc::O_RDWR | libc::O_CLOEXEC) };
    assert!(fd >= 0);
    lock_stream_file(fd).expect("the stream writer's lock");
    let refused = crate::utility::write_atomic_path(&dest, b"replacement");
    unlock_and_close(fd);
    let e = refused.expect_err("a file a stream is writing was replaced");
    assert!(e.to_string().contains("stream"), "unexpected error: {e}");
    assert_eq!(std::fs::read(&dest).unwrap(), b"streaming");
    assert!(staging_files(&dir).is_empty(), "staging files left: {:?}", staging_files(&dir));
}

#[cfg(target_os = "linux")]
#[test]
fn a_descendant_with_its_ancestors_pid_opens_its_own_nexus_connection() {
    use std::io::{Read, Write};
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stdio_sock_pid");
    let sock = dir.join("nexus.sock");
    let ran = crate::test_support::as_pid_one(move || {
        let listener = std::os::unix::net::UnixListener::bind(&sock).unwrap();
        crate::fork_policy::set_test_env(morloc_runtime_types::env::NEXUS_STDIO_SOCK.name, Some(sock.as_os_str()));
        with_stdio_sock(|_| Ok(())).unwrap();
        let (_ancestor_conn, _) = listener.accept().unwrap();
        let wrote = crate::test_support::in_a_descendant_with_the_same_pid(|| {
            with_stdio_sock(|s| s.write_all(b"d").map_err(MorlocError::Io)).is_ok()
        });
        listener.set_nonblocking(true).unwrap();
        let fresh = match listener.accept() {
            Ok((mut conn, _)) => {
                conn.set_nonblocking(false).unwrap();
                let mut b = [0u8; 1];
                conn.read_exact(&mut b).is_ok() && &b == b"d"
            }
            Err(_) => false,
        };
        wrote && fresh
    });
    assert_ne!(ran, Some(false), "a descendant sharing its ancestor's pid used its ancestor's connection");
}

#[test]
fn the_nexus_connection_works_from_a_thread_local_destructor() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stdio_sock_dtor");
    let sock = dir.join("nexus.sock");
    let listener = std::os::unix::net::UnixListener::bind(&sock).unwrap();
    let ok = crate::test_support::exits_cleanly_in_a_forked_child(move || {
        struct UsesTheNexus;
        impl Drop for UsesTheNexus {
            fn drop(&mut self) {
                let _ = with_stdio_sock(|_| Ok(()));
            }
        }
        thread_local! {
            static LATE: UsesTheNexus = const { UsesTheNexus };
        }
        crate::fork_policy::set_test_env(morloc_runtime_types::env::NEXUS_STDIO_SOCK.name, Some(sock.as_os_str()));
        std::thread::spawn(|| {
            LATE.with(|_| {});
            with_stdio_sock(|_| Ok(())).unwrap();
        })
        .join()
        .is_ok()
    });
    drop(listener);
    assert!(ok, "using the nexus connection from a thread-local destructor aborted");
}

#[test]
fn a_forked_child_does_not_share_its_parents_nexus_connection() {
    use std::io::{Read, Write};
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stdio_sock");
    let sock = dir.join("nexus.sock");
    let ok = crate::test_support::exits_cleanly_in_a_forked_child(move || {
        let listener = std::os::unix::net::UnixListener::bind(&sock).unwrap();
        crate::fork_policy::set_test_env(morloc_runtime_types::env::NEXUS_STDIO_SOCK.name, Some(sock.as_os_str()));
        with_stdio_sock(|_| Ok(())).unwrap();
        let (_parent_conn, _) = listener.accept().unwrap();

        // Requests and replies on one socket from two processes interleave:
        // a child must open its own connection. The child names itself on
        // whatever connection it uses, so its pid arrives on a new one only
        // if it opened one.
        let pid = crate::test_support::fork_child(60, || {
            let me = unsafe { libc::getpid() };
            with_stdio_sock(|s| s.write_all(&me.to_le_bytes()).map_err(MorlocError::Io)).is_ok()
        })
        .pid();
        listener.set_nonblocking(true).unwrap();
        let began = std::time::Instant::now();
        let peer = loop {
            match listener.accept() {
                Ok((mut conn, _)) => {
                    let mut buf = [0u8; std::mem::size_of::<libc::pid_t>()];
                    let mut got = 0;
                    while got < buf.len() && began.elapsed() < std::time::Duration::from_secs(3) {
                        match conn.read(&mut buf[got..]) {
                            Ok(0) => break,
                            Ok(n) => got += n,
                            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                                std::thread::sleep(std::time::Duration::from_millis(5));
                            }
                            Err(_) => break,
                        }
                    }
                    break (got == buf.len()).then(|| libc::pid_t::from_le_bytes(buf));
                }
                Err(_) if began.elapsed() < std::time::Duration::from_secs(3) => {
                    std::thread::sleep(std::time::Duration::from_millis(5));
                }
                Err(_) => break None,
            }
        };
        crate::test_support::wait_status(pid);
        peer == Some(pid)
    });
    assert!(ok, "the child reused its parent's connection");
}

fn drain_frames(h: i64) -> Result<usize, MorlocError> {
    let mut n = 0;
    while let Some(p) = shared_next_frame(h)? {
        shm::shfree(p)?;
        n += 1;
    }
    Ok(n)
}

fn append_one(path: &str) {
    let h = append_to_path(path, &crate::test_support::root("ai8")).unwrap();
    write_json_batch(h, &parse_schema("ai8").unwrap(), "[7, 7]", crate::compression::CompressionLevel::NONE);
    close_handle(h).unwrap();
}

#[test]
fn a_stream_being_read_survives_an_append() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("read_append");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    write_int_stream(&path, &[&[1, 2], &[3, 4]]);

    // An append cuts the footer a reader stops at and writes over it;
    // the reader must see the stream as it was when it opened it.
    let code = crate::test_support::fork_child(60, move || {
        let h = open_istream(&p).unwrap();
        append_one(&p);
        matches!(drain_frames(h), Ok(2)) && close_handle(h).is_ok()
    })
    .wait();
    assert_eq!(code, 0, "a reader of an appended stream failed (over 100: killed by a signal)");
    assert_eq!(stream_len(&path), 6);
}

#[test]
fn a_reader_stops_where_a_live_writer_was_when_it_opened() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("read_live");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    write_json_batch(w, &parse_schema("ai8").unwrap(), "[1, 2]", crate::compression::CompressionLevel::NONE);
    shared_flush_buffer(w).unwrap();

    // The writer's next sub-packet lands over the temp footer a reader
    // opened against; the reader must not read the head of one and the
    // half-written body of another.
    let r = open_istream(&p).unwrap();
    write_json_batch(w, &parse_schema("ai8").unwrap(), "[3]", crate::compression::CompressionLevel::NONE);
    shared_flush_buffer(w).unwrap();
    let read = drain_frames(r);
    close_handle(w).unwrap();
    assert_eq!(read.unwrap(), 1);
}

#[test]
fn appending_to_an_unclosed_stream_keeps_what_it_holds() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_unclosed");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();

    // A writer that ended without @close leaves its sub-packets behind a
    // temp footer; resuming must keep them.
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    write_json_batch(w, &parse_schema("ai8").unwrap(), "[1, 2]", crate::compression::CompressionLevel::NONE);
    shared_flush_buffer(w).unwrap();
    write_json_batch(w, &parse_schema("ai8").unwrap(), "[3]", crate::compression::CompressionLevel::NONE);
    shared_flush_buffer(w).unwrap();
    shared_discard_handle(w).unwrap();
    let a = append_to_path(&p, &crate::test_support::root("ai8")).unwrap();
    write_json_batch(a, &parse_schema("ai8").unwrap(), "[4, 5]", crate::compression::CompressionLevel::NONE);
    close_handle(a).unwrap();
    let f = open_ifile(&p).unwrap();
    let layout = shared_stream_layout(f).unwrap();
    close_handle(f).unwrap();
    let held: Vec<u64> = layout.iter().map(|(_, n, _)| *n).collect();
    assert_eq!(held, vec![2, 1, 2], "the sub-packets written before the append were lost");
}

#[test]
fn appending_to_an_unclosed_compressed_stream_keeps_its_counts() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_unclosed_z");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    let list = parse_schema("ai8").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    for json in ["[1, 2, 3]", "[4]"] {
        write_json_batch(w, &list, json, level);
        shared_flush_buffer(w).unwrap();
    }
    shared_discard_handle(w).unwrap();
    drop(_depth);
    let a = append_to_path(&p, &crate::test_support::root("ai8")).unwrap();
    write_json_batch(a, &parse_schema("ai8").unwrap(), "[5, 6]", crate::compression::CompressionLevel::NONE);
    close_handle(a).unwrap();
    let f = open_ifile(&p).unwrap();
    let layout = shared_stream_layout(f).unwrap();
    close_handle(f).unwrap();
    let held: Vec<u64> = layout.iter().map(|(_, n, _)| *n).collect();
    assert_eq!(held, vec![3, 1, 2]);
}

/// Mostly zero, so the long-mode levels compress it quickly, with a
/// marked byte every 4093 that shows where each frame's bytes landed.
fn frame_test_byte(i: usize) -> u8 {
    if i % 4093 == 0 { (i / 4093 % 251) as u8 + 1 } else { 0 }
}

/// Write one element, a vector of `n` bytes, at `level`, close, and
/// return its one sub-packet's bytes and frame sizes.
fn write_bytes_stream(p: &str, level: u8, n: usize) -> (Vec<u8>, Vec<u64>) {
    use morloc_runtime_types::shm_types::Array;
    let w = open_ostream_with_schema(p, &crate::test_support::root("aau1")).unwrap();
    let v = shm::shmalloc(32 + n).unwrap();
    unsafe {
        let inner = v.add(16);
        let data = v.add(32);
        for i in 0..n {
            *data.add(i) = frame_test_byte(i);
        }
        *(v as *mut Array) = Array { size: 1, data: shm::abs2rel(inner).unwrap() };
        *(inner as *mut Array) = Array { size: n, data: shm::abs2rel(data).unwrap() };
    }
    let lvl = crate::compression::CompressionLevel::from_u8(level).unwrap();
    write_subpacket(w, lvl, v).unwrap();
    shm::shfree(v).unwrap();
    close_handle(w).unwrap();
    let bytes = std::fs::read(p).unwrap();
    let mut at = 0usize;
    let mut found = Vec::new();
    while at + PKT_HEADER_SIZE <= bytes.len() && bytes[at..at + 4] == [0x6d, 0xf8, 0x07, 0x07] {
        let offset = u32::from_le_bytes(bytes[at + 20..at + 24].try_into().unwrap()) as usize;
        let length = u64::from_le_bytes(bytes[at + morloc_runtime_types::packet::PKT_LENGTH_OFF..at + PKT_HEADER_SIZE].try_into().unwrap()) as usize;
        if bytes[at + 15] == morloc_runtime_types::packet::PACKET_COMPRESSION_ZSTD {
            let frames = morloc_runtime_types::packet::read_frame_index_from_meta(&bytes[at..at + PKT_HEADER_SIZE + offset])
                .unwrap()
                .expect("a compressed sub-packet has a frame index");
            found.push((bytes[at..at + PKT_HEADER_SIZE + offset + length].to_vec(), frames));
        }
        // A stream packet (type 3, FMT-2) encloses the sub-packets.
        at += PKT_HEADER_SIZE + offset + if bytes[at + 12] == 3 { 0 } else { length };
    }
    assert_eq!(found.len(), 1, "expected one compressed sub-packet");
    let (sub, frames) = found.remove(0);
    (sub, frames.iter().map(|f| f.uncompressed_size).collect())
}

/// The data packets (FMT-2 type 0) inside a stream file, in order.
fn data_subpackets(bytes: &[u8]) -> Vec<Vec<u8>> {
    let mut at = 0usize;
    let mut out = Vec::new();
    while at + PKT_HEADER_SIZE <= bytes.len() && bytes[at..at + 4] == [0x6d, 0xf8, 0x07, 0x07] {
        let offset = u32::from_le_bytes(bytes[at + 20..at + 24].try_into().unwrap()) as usize;
        let length = u64::from_le_bytes(bytes[at + morloc_runtime_types::packet::PKT_LENGTH_OFF..at + PKT_HEADER_SIZE].try_into().unwrap()) as usize;
        match bytes[at + 12] {
            0 => out.push(bytes[at..at + PKT_HEADER_SIZE + offset + length].to_vec()),
            3 => {
                at += PKT_HEADER_SIZE + offset;
                continue;
            }
            _ => {}
        }
        at += PKT_HEADER_SIZE + offset + length;
    }
    out
}

/// Write each of `batches` as one `@write` of `list`, flushing after
/// each, to a new stream at `p`; return the last batch as the runtime
/// prints it.
fn write_json_stream(p: &str, list: &str, batches: &[&str]) -> String {
    let schema = parse_schema(list).unwrap();
    let w = open_ostream_with_schema(p, &crate::test_support::root(list)).unwrap();
    let level = crate::compression::CompressionLevel::from_u8(0).unwrap();
    let mut shown = String::new();
    for json in batches {
        let v = crate::json::read_json_with_schema(json, &schema).unwrap();
        shown = crate::json::voidstar_to_json_string(v, &schema).unwrap();
        write_subpacket(w, level, v).unwrap();
        shm::shfree(v).unwrap();
        shared_flush_buffer(w).unwrap();
    }
    close_handle(w).unwrap();
    shown
}

/// The JSON of a batch as `shared_next_with` hands it over, read
/// wherever it lies.
fn batch_json(data: *const u8, space: voidstar::MorlocSpace, list: &Schema) -> String {
    let block = if space.base.is_null() {
        None
    } else {
        let bytes = unsafe { std::slice::from_raw_parts(space.base, space.len) };
        Some(voidstar::read_binary(bytes, list).unwrap())
    };
    let at = block.unwrap_or(data as AbsPtr);
    let s = crate::json::voidstar_to_json_string(at, list).unwrap();
    if let Some(b) = block {
        shm::shfree(b).unwrap();
    }
    s
}

/// SLOT-25: each batch decoded where it lies is the batch `@next`
/// copies out, compressed or not, to the empty batch at the end.
#[test]
fn a_batch_decoded_in_place_is_the_batch_next_returns() {
    let _shm = crate::own_test_registry();
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(64 * 1024);
    let dir = TempDir::new("next_with");
    let list = "at3sai4?f8";
    let schema = parse_schema(list).unwrap();
    let rows = format!(
        "[{}]",
        (0..2000).map(|i| format!("[\"{}\", [{}], {}]", "q".repeat(i % 97), i % 5, if i % 2 == 0 { "null" } else { "2.5" }))
            .collect::<Vec<_>>().join(",")
    );
    for level in [0u8, 3] {
        let p = dir.join(format!("l{level}.idx")).to_str().unwrap().to_string();
        let w = open_ostream_with_schema(&p, &crate::test_support::root(list)).unwrap();
        write_json_batch(w, &schema, &rows, crate::compression::CompressionLevel::from_u8(level).unwrap());
        close_handle(w).unwrap();

        let copied = open_istream(&p).unwrap();
        let in_place = open_istream(&p).unwrap();
        let mut batches = 0;
        let mut mapped = 0;
        loop {
            let c = next_subpacket(copied).unwrap();
            let want = crate::json::voidstar_to_json_string(c, &schema).unwrap();
            shm::shfree(c).unwrap();
            let mut got = String::new();
            shared_next_with(in_place, &mut |data, space| {
                if !space.base.is_null() && want != "[]" {
                    mapped += 1;
                }
                got = batch_json(data, space, &schema)
            })
            .unwrap();
            assert_eq!(got, want, "level {level}, batch {batches}");
            if want == "[]" {
                break;
            }
            batches += 1;
        }
        assert!(batches > 2, "level {level}: {batches} batches");
        if level == 0 {
            assert_eq!(mapped, batches, "an uncompressed batch was not read where it is mapped");
        } else {
            assert_eq!(mapped, 0, "a compressed batch was read from the file");
        }
        close_handle(copied).unwrap();
        close_handle(in_place).unwrap();
    }
}

/// SLOT-25: a decoder that reports failure leaves the claim released:
/// the next `@next` reads the next batch and the handle closes.
#[test]
fn a_decoder_that_fails_still_releases_its_claim() {
    unsafe extern "C" fn refuse(_: *mut std::ffi::c_void, _: *const std::ffi::c_void, _: voidstar::MorlocSpace) -> i32 {
        1
    }
    unsafe extern "C" fn count(c: *mut std::ffi::c_void, data: *const std::ffi::c_void, space: voidstar::MorlocSpace) -> i32 {
        let schema = parse_schema("ai8").unwrap();
        *(c as *mut String) = batch_json(data as *const u8, space, &schema);
        0
    }
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("next_with_fail");
    let path = dir.join("ints.idx");
    write_int_stream(&path, &[&[1, 2], &[3]]);
    let r = open_istream(path.to_str().unwrap()).unwrap();
    let mut err = std::ptr::null_mut();
    let idle = || PROCESS_LOCAL_SLOTS.lock().as_ref().and_then(|m| m.get(&r).map(|s| s.idle.len())).unwrap_or(0);
    let rc = unsafe { crate::intrinsics::mlc_next_with(r, Some(refuse), std::ptr::null_mut(), &mut err) };
    assert_eq!(rc, 1);
    assert!(err.is_null());
    assert_eq!(idle(), 1, "the failed decode did not give its slot back");
    let mut got = String::new();
    let rc = unsafe { crate::intrinsics::mlc_next_with(r, Some(count), &mut got as *mut String as *mut std::ffi::c_void, &mut err) };
    assert_eq!(idle(), 1, "a second slot was attached");
    assert_eq!(rc, 0);
    assert_eq!(got, "[3]");
    close_handle(r).unwrap();
}

/// Each of `batches` (JSON lists of `list`) as one flushed `@write` at
/// `level`, so each is a sub-packet of its own.
fn write_level_stream(p: &str, list: &str, level: u8, batches: &[String]) {
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    crate::test_support::write_stream(std::path::Path::new(p), list, level, batches);
}

/// The elements of a piece `shared_ifile_slice_with` hands over, as JSON.
fn piece_values(data: *const u8, space: voidstar::MorlocSpace, list: &Schema) -> Vec<serde_json::Value> {
    let dst = shm::shcalloc(1, list.width).unwrap();
    let mut parts = vec![dst];
    unsafe { voidstar::deep_copy_alloc(data, dst as *mut u8, list, &space, voidstar::CopyAlloc::Recording(&mut parts)) }.unwrap();
    let s = crate::json::voidstar_to_json_string(dst, list).unwrap();
    for p in parts {
        shm::shfree(p).unwrap();
    }
    match serde_json::from_str(&s).unwrap() {
        serde_json::Value::Array(xs) => xs,
        v => panic!("a piece is not a list: {v}"),
    }
}

/// What one in-place slice handed over: the count `on_begin` got, and
/// each piece's elements and whether it was read where it is mapped.
struct Pieces {
    begun: Option<usize>,
    pieces: Vec<(Vec<serde_json::Value>, bool)>,
}

fn slice_in_place(h: i64, start: Option<i64>, stop: Option<i64>, list: &Schema) -> Result<Pieces, MorlocError> {
    let mut begun = None;
    let mut pieces = Vec::new();
    let done = shared_ifile_slice_with(
        h,
        start,
        stop,
        &mut |n| {
            begun = Some(n);
            true
        },
        &mut |data, space| {
            pieces.push((piece_values(data, space, list), !space.base.is_null()));
            true
        },
    )?;
    assert!(done);
    Ok(Pieces { begun, pieces })
}

/// SLOT-25: a unit-step slice decoded in place, piece by piece, is the
/// slice `.[start:stop]` copies into one block, compressed or not, for
/// Real, Str and a record holding a Str, within one sub-packet, across
/// two and three, on their boundaries, with negative bounds, empty, and
/// at the last element.
#[test]
fn an_ifile_slice_decoded_in_place_is_the_slice_block() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_in_place");
    let sizes = [5usize, 7, 0, 3, 6];
    let cum = [0i64, 5, 12, 12, 15, 21];
    let elem = |list: &str, i: usize| match list {
        "af8" => format!("{}.5", i),
        "as" => format!("\"{}\"", "s".repeat(i % 11)),
        _ => format!("{{\"n\": {}.25, \"s\": \"{}\"}}", i, "r".repeat(i * 3 % 13)),
    };
    let grid: &[(Option<i64>, Option<i64>)] = &[
        (Some(1), Some(4)),
        (Some(3), Some(9)),
        (Some(3), Some(14)),
        (Some(5), Some(12)),
        (Some(12), Some(15)),
        (None, None),
        (Some(0), Some(21)),
        (Some(-8), Some(-2)),
        (Some(-1), None),
        (Some(20), Some(21)),
        (Some(4), Some(4)),
        (Some(10), Some(3)),
        (Some(30), None),
    ];
    for list in ["af8", "as", "am21nf81ss"] {
        let schema = parse_schema(list).unwrap();
        let mut at = 0;
        let batches: Vec<String> = sizes
            .iter()
            .map(|&n| {
                let b = format!("[{}]", (at..at + n).map(|i| elem(list, i)).collect::<Vec<_>>().join(","));
                at += n;
                b
            })
            .collect();
        for level in [0u8, 3] {
            let p = dir.join(format!("{list}-{level}.idx")).to_str().unwrap().to_string();
            write_level_stream(&p, list, level, &batches);
            let f = open_ifile(&p).unwrap();
            for &(start, stop) in grid {
                let block = ifile_bracket_slice_with_tail(f, start, stop, None, &[]).unwrap();
                let want: serde_json::Value =
                    serde_json::from_str(&crate::json::voidstar_to_json_string(block, &schema).unwrap()).unwrap();
                shm::shfree(block).unwrap();
                let got = slice_in_place(f, start, stop, &schema).unwrap();
                let joined: Vec<serde_json::Value> = got.pieces.iter().flat_map(|p| p.0.clone()).collect();
                let what = format!("{list} level {level} [{start:?}:{stop:?}]");
                assert_eq!(serde_json::Value::Array(joined.clone()), want, "{what}");
                assert_eq!(got.begun, Some(joined.len()), "{what}");
                let n = joined.len() as i64;
                let lo = match start {
                    Some(s) if s < 0 => (21 + s).max(0),
                    Some(s) => s.min(21),
                    None => 0,
                };
                let spanned = if n == 0 {
                    0
                } else {
                    (0..5).filter(|&k| cum[k + 1] > cum[k] && cum[k] < lo + n && cum[k + 1] > lo).count()
                };
                assert_eq!(got.pieces.len(), spanned, "{what}: one piece per sub-packet spanned");
                assert!(got.pieces.iter().all(|p| p.1 == (level == 0)), "{what}: read from the wrong place");
            }
            close_handle(f).unwrap();
        }
    }
}

/// SLOT-25: an in-place slice checks only the records it reads: a Str
/// that is not text outside the slice is never read, one inside fails it.
#[test]
fn a_slice_checks_only_the_records_it_reads() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_checks_its_records");
    let path = dir.join("t.idx");
    let p = path.to_str().unwrap().to_string();
    write_level_stream(&p, "as", 0, &[r#"["okay", "xyzQxyz", "fine", "good"]"#.to_string()]);
    let mut bytes = std::fs::read(&path).unwrap();
    let at = bytes.windows(7).position(|w| w == b"xyzQxyz").unwrap();
    bytes[at + 3] = 0xff;
    std::fs::write(&path, &bytes).unwrap();
    let schema = parse_schema("as").unwrap();
    let f = open_ifile(&p).unwrap();
    for (start, stop) in [(0, 1), (2, 4), (3, 4)] {
        let got = slice_in_place(f, Some(start), Some(stop), &schema).unwrap();
        assert_eq!(got.begun, Some((stop - start) as usize));
    }
    for (start, stop) in [(0, 4), (1, 2), (1, 3)] {
        let e = slice_in_place(f, Some(start), Some(stop), &schema).err().expect("read a Str that is not text");
        assert!(e.to_string().contains("not valid UTF-8"), "[{start}:{stop}]: {e}");
    }
    close_handle(f).unwrap();
}

/// SLOT-25: a decoder failing on the second piece ends the slice with
/// every copy released but the ends SLOT-34 keeps, which the close
/// releases.
#[test]
fn a_slice_decoder_that_fails_releases_every_copy() {
    unsafe extern "C" fn begin(_: *mut std::ffi::c_void, _: u64) -> i32 {
        0
    }
    unsafe extern "C" fn second_fails(c: *mut std::ffi::c_void, _: *const std::ffi::c_void, _: voidstar::MorlocSpace) -> i32 {
        let n = &mut *(c as *mut usize);
        *n += 1;
        (*n == 2) as i32
    }
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_decoder_fails");
    let path = dir.join("c.idx");
    write_compressed_runs(&path, 5, 6);
    let before = live_blocks();
    let f = open_ifile(path.to_str().unwrap()).unwrap();
    let opened = live_blocks();
    let bounds = [crate::intrinsics::IFileWalkArg::opt(Some(2)), crate::intrinsics::IFileWalkArg::opt(Some(28))];
    let mut calls = 0usize;
    let mut err = std::ptr::null_mut();
    let rc = unsafe {
        crate::intrinsics::mlc_ifile_slice_with(
            f, bounds.as_ptr(), Some(begin), Some(second_fails), &mut calls as *mut usize as *mut std::ffi::c_void, &mut err,
        )
    };
    assert_eq!(rc, 1);
    assert!(err.is_null());
    assert_eq!(calls, 2, "the slice went on after its decoder failed");
    let cached = with_process_local_slot(f, |local, _| {
        Ok(local.cache.entries.iter().map(|e| e.subpacket_idx).collect::<Vec<_>>())
    })
    .unwrap();
    assert_eq!(cached, vec![0], "only the first end is kept");
    assert_eq!(live_blocks(), opened + cached.len(), "a piece's copy outlived the slice");
    close_handle(f).unwrap();
    assert_eq!(live_blocks(), before);
}

/// SLOT-25: a handle closed by the decoder of the first piece fails the
/// slice at the second, and nothing is left behind.
#[test]
fn a_slice_fails_when_its_handle_closes_between_pieces() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_closed_between");
    for level in [0u8, 3] {
        let p = dir.join(format!("i{level}.idx")).to_str().unwrap().to_string();
        write_level_stream(&p, "ai8", level, &["[1,2,3]".to_string(), "[4,5]".to_string(), "[6,7,8]".to_string()]);
        let before = live_blocks();
        let f = open_ifile(&p).unwrap();
        let mut pieces = 0;
        let r = shared_ifile_slice_with(f, Some(1), None, &mut |_| true, &mut |_, _| {
            pieces += 1;
            close_handle(f).unwrap();
            true
        });
        let e = r.err().expect("a slice read on after its handle closed");
        assert!(e.to_string().contains("closed"), "level {level}: {e}");
        assert_eq!(pieces, 1);
        assert!(shared_ifile_slice_with(f, Some(1), None, &mut |_| true, &mut |_, _| true).is_err());
        assert_eq!(live_blocks(), before, "level {level}: the slice left blocks behind");
    }
}

/// SLOT-25: the pages of a wholly read interior sub-packet, dropped from
/// the mapping, read back the same.
#[test]
fn a_dropped_slice_page_reads_back() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_dropped_pages");
    let p = dir.join("r.idx").to_str().unwrap().to_string();
    let batches: Vec<String> = (0..6)
        .map(|b| format!("[{}]", (0..3000).map(|i| format!("{}.5", b * 3000 + i)).collect::<Vec<_>>().join(",")))
        .collect();
    write_level_stream(&p, "af8", 0, &batches);
    let schema = parse_schema("af8").unwrap();
    let f = open_ifile(&p).unwrap();
    let first = slice_in_place(f, Some(100), Some(17000), &schema).unwrap();
    let again = slice_in_place(f, Some(100), Some(17000), &schema).unwrap();
    let inner = slice_in_place(f, Some(4000), Some(5000), &schema).unwrap();
    close_handle(f).unwrap();
    assert_eq!(first.pieces.len(), 6);
    let values = |p: &Pieces| p.pieces.iter().flat_map(|x| x.0.clone()).collect::<Vec<_>>();
    assert_eq!(values(&first), values(&again));
    assert_eq!(values(&inner), values(&first)[3900..4900].to_vec());
    assert_eq!(values(&first)[0], serde_json::json!(100.5));
}

/// SLOT-20: an element written into a write buffer reused from an
/// earlier sub-packet is laid out exactly as over any other contents:
/// no byte of what the buffer held survives in an alignment gap, and
/// the elements read back unchanged. Two streams write first batches
/// of one layout and different bytes, then the same batch.
#[test]
fn written_elements_do_not_depend_on_a_reused_buffer() {
    let _shm = crate::own_test_registry();
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(64 * 1024);
    let dir = TempDir::new("reused_buffer");
    let list = "at3sai4?f8";
    let row = |i: usize, fill: char, big: bool| {
        let s: String = std::iter::repeat(fill).take((i * 37) % 301).collect();
        let xs: Vec<String> = (0..(i * 11) % 23)
            .map(|k| if big { (-1 - k as i64).to_string() } else { 0.to_string() })
            .collect();
        let opt = if i % 3 == 0 { "null".to_string() } else if big { "-1e300".to_string() } else { "0.0".to_string() };
        format!("[\"{s}\", [{}], {opt}]", xs.join(","))
    };
    let first = |fill: char, big: bool| format!("[{}]", (0..1500).map(|i| row(i, fill, big)).collect::<Vec<_>>().join(","));
    let then = format!("[{}]", (0..1500).map(|i| row(i * 5 + 3, 'a', false)).collect::<Vec<_>>().join(","));
    let (dirty, plain) = (first('z', true), first('a', false));

    let a = dir.join("a.idx").to_str().unwrap().to_string();
    let b = dir.join("b.idx").to_str().unwrap().to_string();
    let shown = write_json_stream(&a, list, &[&dirty, &then]);
    write_json_stream(&b, list, &[&plain, &then]);

    // The first batch starts on a fresh buffer in both streams, so it
    // fills as many sub-packets as it does in a stream of its own.
    let c = dir.join("c.idx").to_str().unwrap().to_string();
    write_json_stream(&c, list, &[&plain]);
    let k = data_subpackets(&std::fs::read(&c).unwrap()).len();

    let after_dirty = data_subpackets(&std::fs::read(&a).unwrap());
    let after_plain = data_subpackets(&std::fs::read(&b).unwrap());
    assert_eq!(after_dirty.len(), after_plain.len());
    let n = after_dirty.len();
    assert!(k > 4 && n > k + 4, "{n} sub-packets, {k} in the first batch: too few buffers reused");
    assert!(after_dirty[..k] != after_plain[..k], "the first batches wrote the same bytes");
    assert!(
        after_dirty[k..] == after_plain[k..],
        "bytes a reused buffer held before changed the sub-packets written into it"
    );

    let schema = parse_schema(list).unwrap();
    let r = open_istream(&a).unwrap();
    let mut back = Vec::new();
    while let Some(f) = shared_next_frame(r).unwrap() {
        let s = crate::json::voidstar_to_json_string(f, &schema).unwrap();
        back.push(s[1..s.len() - 1].to_string());
        shm::shfree(f).unwrap();
    }
    close_handle(r).unwrap();
    let all = format!("[{}]", back.into_iter().filter(|s| !s.is_empty()).collect::<Vec<_>>().join(","));
    assert!(all.ends_with(&shown[1..]), "the elements read back differ from those written");
}

/// ZIP-9, SLOT-24: a compressed sub-packet is cut into frames whose
/// size is a function of the level alone, so its bytes never depend on
/// the queue; frames decode back to the elements written. 17 MiB is
/// larger than a write buffer, so it also takes the oversize path, and
/// at level 7 makes a full 16 MiB frame and a short one.
#[test]
fn compressed_subpackets_are_cut_into_frames_fixed_by_the_level() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("frames_per_level");
    for (level, n, frame) in [(3u8, (5 << 20) + 3, 2u64 << 20), (3, (17 << 20) + 5, 2 << 20), (7, (17 << 20) + 5, 16 << 20)] {
        let p = dir.join(format!("l{level}-{n}.idx")).to_str().unwrap().to_string();
        let (bytes, frames) = write_bytes_stream(&p, level, n);
        let payload: u64 = frames.iter().sum();
        assert_eq!(frames.len() as u64, payload.div_ceil(frame), "level {level}: {frames:?}");
        assert!(frames[..frames.len() - 1].iter().all(|&f| f == frame), "level {level}: {frames:?}");
        assert!(frames.len() >= 2, "level {level}, {n} bytes: one frame proves nothing about the cut");

        let again = {
            let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(1);
            write_bytes_stream(&p, level, n).0
        };
        assert!(bytes == again, "level {level}: the sub-packet's bytes depend on the queue depth");

        let r = open_istream(&p).unwrap();
        let got = shared_next_frame(r).unwrap().expect("one sub-packet");
        let outer = unsafe { &*(got as *const morloc_runtime_types::shm_types::Array) };
        assert_eq!(outer.size, 1);
        let arr = unsafe { &*(shm::rel2abs(outer.data).unwrap() as *const morloc_runtime_types::shm_types::Array) };
        assert_eq!(arr.size, n);
        let data = shm::rel2abs(arr.data).unwrap();
        let read = unsafe { std::slice::from_raw_parts(data as *const u8, n) };
        assert!(read.iter().enumerate().all(|(i, &b)| b == frame_test_byte(i)), "level {level}: data changed");
        shm::shfree(got).unwrap();
        close_handle(r).unwrap();
    }
}

#[test]
fn a_saved_value_is_not_appended_to() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_data_packet");
    let path = dir.join("saved.dat");
    let p = path.to_str().unwrap().to_string();
    let bytes = build_int_voidstar_subpacket(&[1, 2]);
    std::fs::write(&path, &bytes).unwrap();

    // A file holding one value has no stream to resume: appending would
    // leave elements after it that no reader sees.
    let e = append_to_path(&p, &crate::test_support::root("ai8")).expect_err("@append resumed a saved value");
    assert!(format!("{e:?}").contains("single value"), "unexpected error: {e:?}");
    assert_eq!(std::fs::read(&path).unwrap(), bytes);
}

#[test]
fn readers_keep_the_file_they_opened_when_it_is_rewritten() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("read_rewrite");
    let path = dir.join("data.idx");
    let p = path.to_str().unwrap().to_string();
    write_int_stream(&path, &[&[1, 2], &[3, 4], &[5, 6]]);

    // Rewriting a file being read must not pull its pages from under
    // the readers.
    let code = crate::test_support::fork_child(60, move || {
        let file = open_ifile(&p).unwrap();
        let stream = open_istream(&p).unwrap();
        let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
        close_handle(h).unwrap();
        let read = handle_length(file).ok() == Some(6) && matches!(drain_frames(stream), Ok(3));
        read && close_handle(file).is_ok() && close_handle(stream).is_ok()
    })
    .wait();
    assert_eq!(code, 0, "a reader of a rewritten file failed (over 100: killed by a signal)");
    assert_eq!(stream_len(&path), 0, "the rewrite is not visible at the path");
}

#[test]
fn rewriting_through_a_symlink_keeps_the_link_and_the_mode() {
    use std::os::unix::fs::PermissionsExt;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("rewrite_link");
    let target = dir.join("target.idx");
    let link = dir.join("link.idx");
    write_int_stream(&target, &[&[1, 2]]);
    std::fs::set_permissions(&target, std::fs::Permissions::from_mode(0o640)).unwrap();
    std::os::unix::fs::symlink(&target, &link).unwrap();
    let h = open_ostream_with_schema(link.to_str().unwrap(), &crate::test_support::root("ai4")).unwrap();
    close_handle(h).unwrap();
    assert!(std::fs::symlink_metadata(&link).unwrap().file_type().is_symlink());
    assert_eq!(stream_len(&target), 0);
    let mode = std::fs::metadata(&target).unwrap().permissions().mode() & 0o777;
    assert_eq!(mode, 0o640);
}

#[test]
fn a_file_that_cannot_be_replaced_is_rewritten_in_place_unless_read() {
    use std::os::unix::fs::PermissionsExt;
    if unsafe { libc::geteuid() } == 0 {
        eprintln!("skipped: root writes any directory, so the rename never fails");
        return;
    }
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("rewrite_readonly_dir");
    let path = dir.join("out.idx");
    let p = path.to_str().unwrap().to_string();
    write_int_stream(&path, &[&[1, 2]]);
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o555)).unwrap();

    // A directory this process may not write cannot take a new file;
    // the old one is rewritten where it is, but not while it is read.
    let reader = open_ifile(&p).unwrap();
    let refused = open_ostream_with_schema(&p, &crate::test_support::root("ai8"));
    close_handle(reader).unwrap();
    let rewritten = open_ostream_with_schema(&p, &crate::test_support::root("ai8"));
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert!(refused.is_err(), "a file being read was rewritten in place");
    close_handle(rewritten.expect("a file nobody reads was not rewritten")).unwrap();
    assert_eq!(stream_len(&path), 0);
}

#[test]
fn a_slot_left_by_a_dead_reader_still_holds_a_file_it_names() {
    use std::os::unix::fs::{MetadataExt, PermissionsExt};
    if unsafe { libc::geteuid() } == 0 {
        eprintln!("skipped: root writes any directory, so the replace path never fails");
        return;
    }
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("dead_reader_identity");
    let read = dir.join("read.idx");
    write_int_stream(&read, &[&[1]]);
    let q = read.to_str().unwrap().to_string();
    let (pid, h, release) = child_reporting(move || open_ifile(&q).unwrap());
    release_forked_holder((pid, release));
    let locked = dir.join("locked");
    std::fs::create_dir(&locked).unwrap();
    let path = locked.join("out.idx");
    write_int_stream(&path, &[&[1, 2]]);
    let meta = std::fs::metadata(&path).unwrap();
    let slot = slot_ref(unpack_handle(h).1).unwrap();
    let named = (slot.file_dev.get(), slot.file_ino.get());
    slot.file_dev.set(meta.dev());
    slot.file_ino.set(meta.ino());
    std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o555)).unwrap();
    let refused = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("ai8"));
    std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o755)).unwrap();
    slot.file_dev.set(named.0);
    slot.file_ino.set(named.1);
    close_handle(h).unwrap();
    let e = refused.expect_err("a file a dead reader's slot names was rewritten in place");
    assert!(matches!(&e, MorlocError::Io(io) if io.kind() == std::io::ErrorKind::PermissionDenied), "{e:?}");
    assert_eq!(stream_len(&path), 2);
}

#[test]
fn an_empty_file_is_written_in_place() {
    use std::os::unix::fs::MetadataExt;
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("empty_in_place");
    let path = dir.join("out.idx");
    std::fs::write(&path, b"").unwrap();
    let ino = std::fs::metadata(&path).unwrap().ino();
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("ai4")).unwrap();
    close_handle(h).unwrap();
    assert_eq!(std::fs::metadata(&path).unwrap().ino(), ino);
}

#[test]
fn a_file_renamed_in_before_the_lock_is_the_one_written() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("rename_before_lock");
    let path = dir.join("out.idx");
    let p = path.to_str().unwrap().to_string();
    std::fs::write(&path, b"").unwrap();

    // A rename landing between the open and the lock would leave the
    // writer writing a file the path no longer names.
    let other = dir.join("other.bin");
    let (o, q) = (other.clone(), path.clone());
    let hook = crate::test_support::arm(&BEFORE_STREAM_LOCK, (p.clone(), Box::new(move || {
        std::fs::write(&o, b"").unwrap();
        std::fs::rename(&o, &q).unwrap();
    })));
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4"));
    drop(hook);
    let h = h.unwrap();
    write_json_batch(h, &parse_schema("ai4").unwrap(), "[1,2]", crate::compression::CompressionLevel::NONE);
    close_handle(h).unwrap();
    assert_eq!(stream_len(&path), 2, "the stream was written to a file the path no longer names");
}

/// Kill a child process while it holds the slot lock of `h`.
fn die_inside(h: i64) {
    let (pid, _, release) = child_reporting(move || {
        let (_, idx) = unpack_handle(h);
        std::mem::forget(SlotGuard::lock_any(slot_ref(idx).unwrap()).unwrap());
        0
    });
    crate::signal_test_child(pid, libc::SIGKILL);
    release_forked_holder((pid, release));
}

/// Run `f` on another thread, failing the test if it has not returned
/// within ten seconds.
fn within_seconds<T: Send + 'static>(what: &str, f: impl FnOnce() -> T + Send + 'static) -> T {
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let _ = tx.send(f());
    });
    rx.recv_timeout(std::time::Duration::from_secs(10))
        .unwrap_or_else(|_| panic!("{what} never returned"))
}

#[test]
fn a_process_dying_inside_a_stream_does_not_hang_the_rest() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("dead_holder");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();

    // A pool killed while it holds a stream's slot (a signal, the OOM
    // killer) must not leave every other process spinning on it.
    die_inside(h);
    let closed = within_seconds("closing a stream whose holder died", move || {
        close_handle(h)
    });
    let e = closed.expect_err("a stream a process died inside closed cleanly");
    assert!(format!("{e:?}").contains("died"), "unexpected error: {e:?}");

    // The failed close still ends the stream: the handle is gone, and
    // the path and the slot can be used again.
    assert!(close_handle(h).is_err());
    let h2 = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).expect("reopen after the failed close");
    close_handle(h2).unwrap();
}

#[test]
fn readers_of_a_stream_a_process_died_inside_are_refused() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("dead_reader");
    let path = dir.join("in.idx");
    write_int_stream(&path, &[&[1, 2], &[3, 4]]);
    let h = open_istream(path.to_str().unwrap()).unwrap();

    // A reader that died inside the lock may have left the cursor
    // half-advanced; the stream is not read past that.
    die_inside(h);
    let next = within_seconds("reading a stream whose holder died", move || {
        next_subpacket(h).map(|_| ())
    });
    assert!(next.is_err(), "a stream a process died inside was read");
    assert!(close_handle(h).is_err());
    let h2 = open_istream(path.to_str().unwrap()).unwrap();
    close_handle(h2).unwrap();
}

#[test]
fn a_panic_inside_a_stream_poisons_it() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("panic_inside");
    let path = dir.join("log.idx");
    let p = path.to_str().unwrap().to_string();
    let h = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();

    // Unwinding releases the lock as a death would, mid-update.
    let (_, idx) = unpack_handle(h);
    let slot = slot_ref(idx).unwrap();
    let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let _g = SlotGuard::lock(slot).unwrap();
        panic!("inside the slot");
    }));
    assert!(caught.is_err());
    let e = close_handle(h).expect_err("a stream that panicked inside closed cleanly");
    assert!(format!("{e:?}").contains("died"), "unexpected error: {e:?}");
    let h2 = open_ostream_with_schema(&p, &crate::test_support::root("ai4")).unwrap();
    close_handle(h2).unwrap();
}

#[test]
fn a_released_slot_clears_only_its_own_stdio_claim() {
    use std::sync::atomic::Ordering;
    let _shm = crate::own_test_registry();
    registry_bootstrap().unwrap();
    let claim = stdio_claim_slot(STDIO_KIND_STDIN).expect("registry attached");
    let h1 = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as")).unwrap();

    // A slot of the same kind that does not hold the claim, as an open
    // that lost the race to claim it leaves behind.
    let (_, slot, guard) = allocate_slot_cas().unwrap();
    slot.is_stdio.set(1);
    slot.stdio_kind.set(STDIO_KIND_STDIN);
    release_slot_locked(&guard);
    drop(guard);
    assert_eq!(claim.load(Ordering::Acquire), h1, "another slot's release cleared the claim");
    close_handle(h1).unwrap();
    assert_eq!(claim.load(Ordering::Acquire), STDIO_UNCLAIMED);
}

#[test]
fn an_appended_file_matches_one_that_was_opened() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_parity_test");
    let schema = "ai4";

    // Creating by appending and creating by opening must agree, or a
    // log's first record would sit in a differently shaped file than
    // every record after it.
    let a = dir.join("via_append.idx");
    let b = dir.join("via_open.idx");
    let (pa, pb) = (a.to_str().unwrap(), b.to_str().unwrap());
    let _ = std::fs::remove_file(pa);
    let _ = std::fs::remove_file(pb);

    // The registry slot must agree too, not just the bytes: a hint-
    // bearing string reaching one path and the canonical form reaching
    // the other would make a handle's reported schema depend on whether
    // the file happened to exist.
    let h = append_to_path(pa, &crate::test_support::root(schema)).unwrap();
    let via_append = shared_handle_schema_str(h).unwrap();
    close_handle(h).unwrap();
    let g = open_ostream_with_schema(pb, &crate::test_support::root(schema)).unwrap();
    let via_open = shared_handle_schema_str(g).unwrap();
    close_handle(g).unwrap();
    assert_eq!(via_append, via_open, "handle schema must not depend on the path taken");

    assert_eq!(
        std::fs::read(pa).unwrap(),
        std::fs::read(pb).unwrap(),
        "a file created by appending must match one created by opening",
    );

    let _ = std::fs::remove_file(pa);
    let _ = std::fs::remove_file(pb);
}

#[test]
fn append_accepts_hint_bearing_schema() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_hint_test");
    let path = dir.join("hinted.idx");
    let p = path.to_str().unwrap();

    // A two-field record of (Str, Int): the shape `record py => T =
    // "dict"` produces. Stored hint-free, requested with `<dict>`.
    let stored_form = "am24kinds2idj";
    let pool_form = "a<dict>m24kinds2idj";

    let pool_root = morloc_runtime_types::schema::SchemaRoot::compiled(pool_form, Some(stored_form)).unwrap();
    let out = open_ostream_with_schema(p, &pool_root).unwrap();
    close_handle(out).unwrap();

    // FMT-12
    let parsed_hdr = {
        let (mp, sz) = mmap_file_readonly(p).unwrap();
        let parsed = parse_stream_file(p, mp, sz).unwrap();
        unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize); }
        parsed.root.text().to_string()
    };
    assert_eq!(parsed_hdr, stored_form);

    // Appending with the pool's hint-bearing form must work.
    let app = append_to_path(p, &pool_root)
        .expect("append must accept a hint-bearing schema");
    close_handle(app).unwrap();

    // The hint-free form must work too -- a library caller that read
    // the schema back off the file passes this.
    let app2 = append_to_path(p, &crate::test_support::root(stored_form))
        .expect("append must accept the canonical schema");
    close_handle(app2).unwrap();

    // A genuinely different element type is still refused.
    assert!(
        append_to_path(p, &morloc_runtime_types::schema::SchemaRoot::compiled("a<dict>m25alphas4betaj", Some("am25alphas4betaj")).unwrap()).is_err(),
        "append must still reject a different element type",
    );

    let _ = std::fs::remove_file(&path);
}

#[test]
fn handle_encoding_roundtrip() {
    // pack_handle's generation field is 47 bits (bit 63 stays clear so
    // the i64 sentinel domain is reserved for errors), so the test
    // value must fit that bound.
    let g_in: u64 = 0x7EAD_BEEF_CAFE;
    let s_in: usize = 0x1234;
    let h = pack_handle(g_in, s_in);
    let (g, s) = unpack_handle(h);
    assert_eq!(g, g_in);
    assert_eq!(s, s_in);
}

#[test]
fn unknown_kind_is_rejected() {
    let res = open_dispatch("/dev/null", 99);
    assert!(res.is_err());
}

// packets of [Int64] and exercise the full bracket-index path. This
// verifies the wire format, registry, sub-packet locator, element-
// count indexing, mmap walker, and SHM materialisation all work
// together end-to-end without an OStream writer.

use morloc_runtime_types::packet::{
    make_stream_header_block, make_final_footer_packet,
    StreamDiag as TStreamDiag,
    METADATA_HEADER_MAGIC, METADATA_TYPE_SCHEMA_STRING,
    PACKET_FORMAT_VOIDSTAR as VOIDSTAR,
};
use morloc_runtime_types::shm_types::{encode_relptr, Array as ShmArray};
use crate::stream_format::index_tests::{build_int_voidstar_subpacket, stream_file_with_index};

/// A sub-packet whose elements are Strings, so every element carries a
/// sub-allocation below the list. The int builder above produces a value
/// with nothing below the root, which is exactly the shape that never
/// leaked; a leak test needs this one.
///
/// Payload layout, all offsets buffer-relative:
///   [outer Array] [n element Arrays] [concatenated bytes]
fn build_str_voidstar_subpacket(values: &[&str]) -> Vec<u8> {
    let schema_str = "as";
    let schema_bytes = schema_str.as_bytes();
    let schema_len = schema_bytes.len() + 1;
    let padded_meta_len = (8 + schema_len).div_ceil(morloc_runtime_types::packet::METADATA_BLOCK_ALIGNMENT) * morloc_runtime_types::packet::METADATA_BLOCK_ALIGNMENT;

    let n = values.len();
    let hdr = std::mem::size_of::<ShmArray>();
    let elems_at = hdr;
    let bytes_at = elems_at + n * hdr;
    let total_bytes: usize = values.iter().map(|v| v.len()).sum();
    // Round the payload out so the sub-packet that follows starts on the
    // same boundary the first one did. A real writer pads for the same
    // reason; string bytes are the only part of this layout whose length
    // is not already a multiple of the element width.
    let payload_size = (bytes_at + total_bytes).div_ceil(32) * 32;
    let mut payload = vec![0u8; payload_size];

    payload[0..8].copy_from_slice(&(n as u64).to_le_bytes());
    payload[8..16].copy_from_slice(&(encode_relptr(0, elems_at) as i64).to_le_bytes());

    let mut cursor = bytes_at;
    for (i, v) in values.iter().enumerate() {
        let at = elems_at + i * hdr;
        payload[at..at + 8].copy_from_slice(&(v.len() as u64).to_le_bytes());
        payload[at + 8..at + 16]
            .copy_from_slice(&(encode_relptr(0, cursor) as i64).to_le_bytes());
        payload[cursor..cursor + v.len()].copy_from_slice(v.as_bytes());
        cursor += v.len();
    }

    let mut h = PacketHeader::data_mesg(VOIDSTAR, payload_size as u64);
    h.offset = padded_meta_len as u32;
    let mut packet = h.to_bytes().to_vec();
    let mut meta = vec![0u8; padded_meta_len];
    meta[0..3].copy_from_slice(&METADATA_HEADER_MAGIC);
    meta[3] = METADATA_TYPE_SCHEMA_STRING;
    meta[4..8].copy_from_slice(&(schema_len as u32).to_le_bytes());
    meta[8..8 + schema_bytes.len()].copy_from_slice(schema_bytes);
    packet.extend_from_slice(&meta);
    packet.extend_from_slice(&payload);
    packet
}

/// Build a stream file from already-rendered sub-packets.
fn build_stream_file_from(
    value_schema: &str,
    subs: Vec<Vec<u8>>,
    counts: &[u64],
) -> Vec<u8> {
    let mut out = make_stream_header_block(&crate::test_support::root(value_schema)).unwrap();
    let mut entries: Vec<morloc_runtime_types::packet::SubpacketEntry> = Vec::new();
    let mut element_count = 0u64;
    for (sub, &c) in subs.iter().zip(counts) {
        entries.push(morloc_runtime_types::packet::SubpacketEntry {
            offset: out.len() as u64,
            elem_count: c,
        });
        out.extend_from_slice(sub);
        element_count += c;
    }
    let mut diag = TStreamDiag::new();
    diag.subpacket_count = subs.len() as u64;
    diag.element_count = element_count;
    out.extend_from_slice(&make_final_footer_packet(
        &diag, &entries, morloc_runtime_types::packet::FOOTER_STATUS_CLOSED,
    ).unwrap());
    out
}

fn build_stream_file(
    elem_schema: &str,
    sub_values: &[&[i64]],
) -> Vec<u8> {
    let mut out = make_stream_header_block(&crate::test_support::root(&format!("a{elem_schema}"))).unwrap();
    let mut subpacket_entries: Vec<morloc_runtime_types::packet::SubpacketEntry> =
        Vec::with_capacity(sub_values.len());
    let mut element_count: u64 = 0;
    for values in sub_values {
        subpacket_entries.push(morloc_runtime_types::packet::SubpacketEntry {
            offset: out.len() as u64,
            elem_count: values.len() as u64,
        });
        let sub = build_int_voidstar_subpacket(values);
        out.extend_from_slice(&sub);
        element_count += values.len() as u64;
    }
    // Build a final footer carrying StreamDiag (with element_count
    // for `length f`) and the full sub-packet index.
    let mut diag = TStreamDiag::new();
    diag.subpacket_count = sub_values.len() as u64;
    diag.element_count = element_count;
    let footer = make_final_footer_packet(
        &diag, &subpacket_entries,
        morloc_runtime_types::packet::FOOTER_STATUS_CLOSED,
    ).unwrap();
    out.extend_from_slice(&footer);
    out
}

fn ifile_open_error(bytes: Vec<u8>, tag: &str) -> String {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new(tag);
    let path = dir.join("f.idx");
    std::fs::write(&path, bytes).unwrap();
    match open_ifile(path.to_str().unwrap()) {
        Ok(h) => {
            close_handle(h).unwrap();
            String::new()
        }
        Err(e) => e.to_string(),
    }
}

#[test]
fn concat_refuses_a_damaged_index_and_one_that_differs_from_the_sub_packets() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("idx_concat");
    for (name, bytes) in [
        ("swapped", stream_file_with_index(|e, _| e.swap(0, 1))),
        ("permuted", stream_file_with_index(|e, _| {
            let c = e[0].elem_count;
            e[0].elem_count = e[1].elem_count;
            e[1].elem_count = c;
        })),
    ] {
        let src = dir.join(format!("{name}.idx"));
        let dest = dir.join(format!("{name}-out.idx"));
        std::fs::write(&src, bytes).unwrap();
        let msg = concat_files(&[src.to_str().unwrap()], dest.to_str().unwrap())
            .unwrap_err()
            .to_string();
        assert!(msg.contains("corrupt sub-packet index"), "{name}: {msg}");
    }
}

#[test]
fn an_ifile_opens_over_an_index_that_matches_its_sub_packets() {
    assert_eq!(ifile_open_error(stream_file_with_index(|_, _| {}), "idx_ok"), "");
}

#[test]
#[cfg(debug_assertions)]
fn an_ifile_open_runs_the_index_walk_in_a_debug_build() {
    let msg = ifile_open_error(stream_file_with_index(|e, _| {
        let c = e[0].elem_count;
        e[0].elem_count = e[1].elem_count;
        e[1].elem_count = c;
    }), "idx_perm_open");
    assert!(msg.contains("corrupt sub-packet index"), "{msg}");
}

/// Live SHM blocks right now.
fn live_blocks() -> usize {
    let mut hist = [0usize; 40];
    shm::live_block_stats(&mut hist).0
}

/// A stream file is outside data. A string whose recorded length runs
/// past the end of its sub-packet must be refused by every reader, never
/// read beyond the payload.
#[test]
fn a_string_longer_than_its_payload_is_refused() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("overlong");
    let list = parse_schema("as").unwrap();
    let arg = crate::intrinsics::IFileWalkArg::opt;
    for (bad, (lo, hi), unaffected) in [(0usize, (1, 3), r#"["cd","ef"]"#), (2, (0, 2), r#"["ab","cd"]"#)] {
        let mut sub = build_str_voidstar_subpacket(&["ab", "cd", "ef"]);
        let meta = PacketHeader::from_bytes(sub[..PKT_HEADER_SIZE].try_into().unwrap()).unwrap().offset as usize;
        // Each string's slot is a 16-byte header after the list's own;
        // its first 8 bytes are the length.
        let at = PKT_HEADER_SIZE + meta + 16 + bad * 16;
        sub[at..at + 8].copy_from_slice(&(1u64 << 30).to_le_bytes());
        let path = dir.join(format!("overlong-{bad}.idx"));
        std::fs::write(&path, build_stream_file_from("as", vec![sub], &[3])).unwrap();
        let p = path.to_str().unwrap();

        let s = open_istream(p).unwrap();
        assert!(shared_next_frame(s).is_err(), "{bad}: @next accepted an overlong string");
        let _ = shared_discard_handle(s);
        assert!(shared_load_stream_file_as_array(p, Some(&crate::test_support::root("as"))).is_err(), "{bad}: @load accepted it");

        let f = open_ifile(p).unwrap();
        let b = bad as i64;
        assert!(ifile_bracket_index(f, b).is_err(), "{bad}: bracket index");
        assert!(ifile_bracket_slice_with_tail(f, Some(b), Some(b + 1), None, &[]).is_err(), "{bad}: bracket slice");
        assert!(ifile_walk(f, ".[]", &[arg(Some(b))]).is_err(), "{bad}: pattern walk");
        for (i, j) in [(0, 3), (b, b + 1)] {
            let r = ifile_walk(f, ".[:]", &[arg(Some(i)), arg(Some(j)), arg(None)]);
            assert!(r.is_err(), "{bad}: slice .[{i}:{j}] accepted an overlong string");
        }
        let ok = ifile_walk(f, ".[:]", &[arg(Some(lo)), arg(Some(hi)), arg(None)]).unwrap();
        assert_eq!(crate::json::voidstar_to_json_string(ok, &list).unwrap(), unaffected);
        shm::shfree(ok).unwrap();
        close_handle(f).unwrap();
    }
}

/// Every value the runtime hands a pool must be ONE self-contained block.
///
/// A pool releases a value with a single `shfree` of the pointer it was
/// given. That is the only release it performs and there is no
/// schema-aware alternative anywhere on the pool side, so a value built
/// as a graph of blocks loses everything below its root on every call.
/// This runs each value-returning entry point in a loop, releases each
/// result the way a pool does, and fails if the live block count moved.
///
/// The count, not the byte total, is the assertion: a leak of one block
/// per call is the failure, whatever its size.
#[test]
fn a_value_handed_to_a_pool_is_one_block() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("oneblock");

    let strs: &[&str] = &[
        "alpha", "bravo", "charlie", "delta", "echo", "foxtrot",
    ];
    let path = dir.join("strs.idx");
    std::fs::write(&path, build_stream_file_from(
        "as",
        vec![
            build_str_voidstar_subpacket(&strs[..3]),
            build_str_voidstar_subpacket(&strs[3..]),
        ],
        &[3, 3],
    )).unwrap();
    let p = path.to_str().unwrap();

    // Each case runs once to settle whatever it allocates lazily, then
    // the count is taken and the loop must not move it.
    let mut failures: Vec<String> = Vec::new();
    let mut check = |name: &str, mut f: Box<dyn FnMut()>| {
        f();
        let before = live_blocks();
        for _ in 0..8 {
            f();
        }
        let after = live_blocks();
        if after != before {
            failures.push(format!(
                "{}: {} live blocks -> {} over 8 calls", name, before, after
            ));
        }
    };

    check("@next", Box::new(|| {
        let h = open_istream(p).unwrap();
        loop {
            let v = next_subpacket(h).unwrap();
            let empty = unsafe { (*(v as *const shm_types_crate::Array)).size } == 0;
            shm::shfree(v).unwrap();
            if empty { break; }
        }
        let _ = shared_discard_handle(h);
    }));

    check("@load", Box::new(|| {
        let v = shared_load_stream_file_as_array(p, None).unwrap();
        shm::shfree(v).unwrap();
    }));

    check("@ifile .[:]", Box::new(|| {
        let h = open_ifile(p).unwrap();
        let v = ifile_bracket_slice_with_tail(h, None, None, None, &[]).unwrap();
        shm::shfree(v).unwrap();
        let _ = shared_discard_handle(h);
    }));

    let json_strs = "[\"alpha\",\"bravo\",\"charlie\",\"delta\"]";
    let str_list = morloc_runtime_types::schema::parse_schema("as").unwrap();
    check("@read list of Str", Box::new(move || {
        let v = crate::json::read_json_with_schema(json_strs, &str_list).unwrap();
        shm::shfree(v).unwrap();
    }));

    let int_list = morloc_runtime_types::schema::parse_schema("ai4").unwrap();
    check("@read list of Int", Box::new(move || {
        let v = crate::json::read_json_with_schema("[1,2,3,4]", &int_list).unwrap();
        shm::shfree(v).unwrap();
    }));

    assert!(failures.is_empty(), "values that are not one block:\n  {}",
            failures.join("\n  "));
}

#[test]
fn ifile_bracket_index_end_to_end() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test");
    let path = dir.join("ints.idx");

    // Stream-level schema is the ELEMENT type a = Sint64.
    let sub_a: &[i64] = &[10, 20, 30];
    let sub_b: &[i64] = &[40, 50];
    let file_bytes = build_stream_file("i8", &[sub_a, sub_b]);
    std::fs::write(&path, &file_bytes).unwrap();

    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert!(handle > 0);
    assert_eq!(handle_kind(handle).unwrap(), MLC_KIND_IFILE);
    // Footer carries the element count, so `length f` is free.
    assert_eq!(handle_length(handle).unwrap(), 5);

    // Verify random access into both sub-packets.
    let cases: &[(i64, i64)] = &[
        (0, 10),
        (1, 20),
        (2, 30),  // last element of sub-packet 0
        (3, 40),  // first element of sub-packet 1 (crosses boundary)
        (4, 50),
        (-1, 50), // python-style wraparound
        (-5, 10),
    ];
    for &(idx, expected) in cases {
        let ptr = ifile_bracket_index(handle, idx)
            .expect(&format!("bracket_index({}) failed", idx));
        // SAFETY: ptr is an SHM block of sizeof(i64) bytes
        // holding the materialized element.
        let value = unsafe { *(ptr as *const i64) };
        assert_eq!(value, expected, "index {} gave {}, want {}", idx, value, expected);
        shm::shfree(ptr).unwrap();
    }

    // Out-of-bounds error cleanly (no SIGBUS, no panic).
    assert!(ifile_bracket_index(handle, 5).is_err());
    assert!(ifile_bracket_index(handle, -6).is_err());

    close_handle(handle).unwrap();
    // Double-close is a clean error.
    assert!(close_handle(handle).is_err());

    let _ = std::fs::remove_file(&path);
}

/// Verify bracket-slice over a single sub-packet, spanning sub-
/// packets, negative indices, and step.
#[test]
fn ifile_bracket_slice_end_to_end() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_slice");
    let path = dir.join("ints-slice.idx");

    let sub_a: &[i64] = &[10, 20, 30, 40];
    let sub_b: &[i64] = &[50, 60, 70];
    let file_bytes = build_stream_file("i8", &[sub_a, sub_b]);
    std::fs::write(&path, &file_bytes).unwrap();

    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert_eq!(handle_length(handle).unwrap(), 7);

    // Read a slice and verify its contents.
    fn read_slice(handle: i64, start: Option<i64>, stop: Option<i64>, step: Option<i64>)
        -> Vec<i64>
    {
        let ptr = ifile_bracket_slice_with_tail(handle, start, stop, step, &[]).unwrap();
        let arr = unsafe { &*(ptr as *const shm_types_crate::Array) };
        let size = arr.size;
        let out = if size == 0 {
            Vec::new()
        } else {
            let data_abs = shm::rel2abs(arr.data).unwrap();
            let mut v = Vec::with_capacity(size);
            for i in 0..size {
                let p = unsafe { (data_abs as *const i64).add(i) };
                v.push(unsafe { *p });
            }
            v
        };
        shm::shfree(ptr).unwrap();
        out
    }

    // Pure within sub-packet 0: [10, 20, 30, 40][1:3] = [20, 30]
    assert_eq!(read_slice(handle, Some(1), Some(3), None), vec![20, 30]);
    // Spans sub-packet boundary: [10..70][2:6] = [30, 40, 50, 60]
    assert_eq!(read_slice(handle, Some(2), Some(6), None), vec![30, 40, 50, 60]);
    // Full slice w/ defaults: [10, 20, ..., 70]
    assert_eq!(read_slice(handle, None, None, None),
               vec![10, 20, 30, 40, 50, 60, 70]);
    // Step > 1: every other element
    assert_eq!(read_slice(handle, Some(0), Some(7), Some(2)),
               vec![10, 30, 50, 70]);
    // Negative step: reverse
    assert_eq!(read_slice(handle, None, None, Some(-1)),
               vec![70, 60, 50, 40, 30, 20, 10]);
    // Negative bounds: [-3:] = last 3
    assert_eq!(read_slice(handle, Some(-3), None, None), vec![50, 60, 70]);
    // Empty slice: stop <= start with positive step
    assert_eq!(read_slice(handle, Some(3), Some(3), None), Vec::<i64>::new());

    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
}

/// Step zero is a clean runtime error, not a panic.
#[test]
fn ifile_bracket_slice_step_zero_is_error() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_step0");
    let path = dir.join("ints-step0.idx");
    let bytes = build_stream_file("i8", &[&[1i64, 2, 3]]);
    std::fs::write(&path, &bytes).unwrap();
    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert!(ifile_bracket_slice_with_tail(handle, None, None, Some(0), &[]).is_err());
    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
}

/// Hammer the cache: many repeated reads should keep cache size
/// bounded and produce correct values. With a tiny capacity, the
/// clock-hand eviction is exercised.
#[test]
fn ifile_cache_eviction_correct() {
    let _shm = crate::own_test_registry();
    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(256);
    let dir = TempDir::new("stream_test_cache");
    let path = dir.join("ints-cache.idx");
    // 4 sub-packets of 4 elements each. With a 256-byte cap and
    // ~80 bytes per cached sub-packet, only a few fit at a time.
    let sub_a: Vec<i64> = (0..4).collect();
    let sub_b: Vec<i64> = (4..8).collect();
    let sub_c: Vec<i64> = (8..12).collect();
    let sub_d: Vec<i64> = (12..16).collect();
    let bytes = build_stream_file(
        "i8",
        &[&sub_a, &sub_b, &sub_c, &sub_d],
    );
    std::fs::write(&path, &bytes).unwrap();
    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert_eq!(handle_length(handle).unwrap(), 16);

    // Read every element twice; cache hits + misses should both
    // produce the right values.
    for round in 0..2 {
        for i in 0..16i64 {
            let ptr = ifile_bracket_index(handle, i).unwrap();
            let v = unsafe { *(ptr as *const i64) };
            assert_eq!(v, i, "round {} idx {} got {}", round, i, v);
            shm::shfree(ptr).unwrap();
        }
    }
    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
    drop(_cache);
}

// SHM-7: a cached sub-packet's reference handed to an eval is the
// arena's, on a hit as on a miss, so the arena releases one the eval
// leaves behind.
#[test]
fn an_arena_releases_cached_sub_packets_its_eval_left() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("cache_arena");
    let path = dir.join("a.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    let list = parse_schema("ai8").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    write_json_batch(w, &list, "[1, 2, 3]", level);
    close_handle(w).unwrap();
    drop(_depth);

    let f = open_ifile(&p).unwrap();
    let g = crate::eval_arena::enter().unwrap();
    let block = with_process_local_slot(f, |local, _| {
        let miss = cache_get_or_materialize(local, 0)?;
        let hit = cache_get_or_materialize(local, 0)?;
        assert_eq!(miss.arr_base(), hit.arr_base());
        Ok(hit.arr_base())
    })
    .unwrap();
    unsafe { shm::shincref(block) }.unwrap();
    close_handle(f).unwrap();
    drop(g);
    let left = unsafe { shm::reference_count(block) }.unwrap();
    shm::release(block).unwrap();
    assert_eq!(left, 1, "the eval's cached sub-packet references outlived the arena");
}

// SHM-14: a cache hit's reference is the reader's alone; dropping it
// leaves the arena entry the miss recorded.
#[test]
fn a_cache_hit_leaves_the_arena_entry_of_its_miss() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("cache_hit_entry");
    let path = dir.join("h.idx");
    write_compressed_runs(&path, 2, 5);
    let f = open_ifile(path.to_str().unwrap()).unwrap();
    let g = crate::eval_arena::enter().unwrap();
    let (block, after_hit, after_miss) = with_process_local_slot(f, |local, _| {
        let miss = cache_get_or_materialize(local, 0)?;
        let block = miss.arr_base();
        let recorded = crate::eval_arena::has_entry(block);
        let hit = cache_get_or_materialize(local, 0)?;
        drop(hit);
        let after_hit = recorded && crate::eval_arena::has_entry(block);
        drop(miss);
        Ok((block, after_hit, crate::eval_arena::has_entry(block)))
    })
    .unwrap();
    unsafe { shm::shincref(block) }.unwrap();
    close_handle(f).unwrap();
    drop(g);
    let left = unsafe { shm::reference_count(block) }.unwrap();
    shm::release(block).unwrap();
    assert!(after_hit, "dropping the hit took the miss's arena entry");
    assert!(!after_miss, "the miss kept its arena entry after it was freed");
    assert_eq!(left, 1);
}

// SHM-14: every way of reading a compressed stream inside an arena,
// decode-ahead and its spare blocks included, leaves no block behind
// and releases none twice.
#[test]
fn reading_a_stream_inside_an_arena_leaves_no_block() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("arena_reads");
    let path = dir.join("r.idx");
    write_compressed_runs(&path, 24, 50);
    let before = live_blocks();
    {
        let _g = crate::eval_arena::enter().unwrap();
        let h = open_istream(path.to_str().unwrap()).unwrap();
        let mut got = Vec::new();
        for i in 0.. {
            let batch = if i % 2 == 0 {
                next_ints(h)
            } else {
                let mut b = Vec::new();
                shared_next_with(h, &mut |data, _| {
                    let a = unsafe { &*(data as *const shm_types_crate::Array) };
                    if a.size > 0 {
                        let d = shm::rel2abs(a.data).unwrap() as *const i64;
                        b.extend((0..a.size).map(|k| unsafe { *d.add(k) }));
                    }
                })
                .unwrap();
                b
            };
            if batch.is_empty() {
                break;
            }
            got.extend(batch);
        }
        close_handle(h).unwrap();
        assert_eq!(got, (0..1200).collect::<Vec<i64>>());
        let f = open_ifile(path.to_str().unwrap()).unwrap();
        for k in [151i64, 151, 351, 1, 1151, 351] {
            let p = ifile_bracket_index(f, k).unwrap();
            assert_eq!(unsafe { *(p as *const i64) }, k);
        }
        close_handle(f).unwrap();
    }
    assert_eq!(live_blocks(), before, "reads inside an arena changed the live blocks");
}

// SHM-14: a rollback discards the streams opened after its checkpoint and
// keeps those opened before.
#[test]
fn a_rollback_discards_the_streams_opened_after_its_checkpoint() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("arena_slots");
    let open = |name: &str| {
        let h = open_ostream_with_schema(dir.join(name).to_str().unwrap(), &crate::test_support::root("ai8")).unwrap();
        crate::eval_arena::record_slot_if_active(h);
        h
    };
    let g = crate::eval_arena::enter().unwrap();
    let early = open("early.idx");
    let cp = crate::eval_arena::checkpoint();
    let late = open("late.idx");
    crate::eval_arena::rollback_to(cp);
    let late_gone = close_handle(late).is_err();
    let early_open = with_process_local_slot(early, |_, _| Ok(())).is_ok();
    drop(g);
    let early_gone = close_handle(early).is_err();
    assert!(late_gone, "the rollback kept a stream opened after its checkpoint");
    assert!(early_open, "the rollback discarded a stream opened before its checkpoint");
    assert!(early_gone, "the arena's end kept a stream it recorded");
}

fn write_record_batches(path: &std::path::Path, batches: &[std::ops::Range<i64>], level: u8) {
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let json: Vec<String> = batches
        .iter()
        .map(|b| format!("[{}]", b.clone().map(|k| format!("[{k},[{k},{}]]", k + 1)).collect::<Vec<_>>().join(",")))
        .collect();
    crate::test_support::write_stream(path, "at2i8ai8", level, &json);
}

fn walk_json(f: i64, path: &str, args: &[Option<i64>], schema: &str) -> Result<String, MorlocError> {
    let args: Vec<_> = args.iter().map(|a| crate::intrinsics::IFileWalkArg::opt(*a)).collect();
    let p = ifile_walk(f, path, &args)?;
    let r = crate::json::voidstar_to_json_string(p, &parse_schema(schema).unwrap());
    shm::shfree(p).unwrap();
    r
}

fn cached_subpackets(f: i64) -> Vec<u64> {
    let mut ks = with_process_local_slot(f, |local, _| {
        Ok(local.cache.entries.iter().map(|e| e.subpacket_idx).collect::<Vec<_>>())
    })
    .unwrap();
    ks.sort();
    ks
}

fn json_ints(xs: impl Iterator<Item = i64>) -> String {
    format!("[{}]", xs.map(|x| x.to_string()).collect::<Vec<_>>().join(","))
}

#[test]
fn a_field_walk_reads_the_sub_packet_that_holds_its_element() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("walk_subpackets");
    for level in [0u8, 3] {
        let path = dir.join(format!("w{level}.idx"));
        write_record_batches(&path, &[0..1000, 1000..2000, 2000..3000], level);
        let f = open_ifile(path.to_str().unwrap()).unwrap();
        assert_eq!(with_process_local_slot(f, |l, _| Ok(l.subpacket_entries_local.len())).unwrap(), 3);
        assert_eq!(walk_json(f, ".[].0", &[Some(1500)], "i8").unwrap(), "1500");
        if level != 0 {
            assert_eq!(cached_subpackets(f), vec![1], "an index read more than its sub-packet");
        }
        assert_eq!(walk_json(f, ".[].1.[]", &[Some(2500), Some(1)], "i8").unwrap(), "2501");
        assert_eq!(walk_json(f, ".[].0", &[Some(-1)], "i8").unwrap(), "2999");
        assert!(walk_json(f, ".[].0", &[Some(3000)], "i8").is_err());
        assert_eq!(
            walk_json(f, ".(.[].0;.[].1.[])", &[Some(5), Some(2999), Some(0)], "t2i8i8").unwrap(),
            "[5,2999]",
        );
        assert_eq!(
            walk_json(f, ".[:].1.[]", &[None, None, None, Some(0)], "ai8").unwrap(),
            json_ints(0..3000),
        );
        assert_eq!(
            walk_json(f, ".[:].1.[]", &[Some(1), Some(2999), Some(1000), Some(1)], "ai8").unwrap(),
            "[2,1002,2002]",
        );
        assert_eq!(
            walk_json(f, ".[:].1.[]", &[None, None, Some(-997), Some(1)], "ai8").unwrap(),
            json_ints((0..3000).rev().step_by(997).map(|k| k + 1)),
        );
        assert_eq!(walk_json(f, ".[:].1.[]", &[Some(7), Some(7), None, Some(0)], "ai8").unwrap(), "[]");
        close_handle(f).unwrap();
    }
}

#[test]
fn a_read_refuses_a_sub_packet_whose_count_differs_from_the_index() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("count_mismatch");
    let path = dir.join("m.idx");
    write_record_batches(&path, &[0..5, 5..12], 3);
    let f = open_ifile(path.to_str().unwrap()).unwrap();
    with_process_local_slot(f, |local, _| {
        local.subpacket_entries_local[0].elem_count = 3;
        local.subpacket_entries_local[1].elem_count = 9;
        local.subpacket_elem_cum = None;
        Ok(())
    })
    .unwrap();
    let msg = ifile_bracket_index(f, 3).unwrap_err().to_string();
    assert!(msg.contains("corrupt sub-packet index"), "{msg}");
    assert!(ifile_bracket_index(f, 11).is_err());
    assert!(ifile_bracket_slice_with_tail(f, None, None, None, &[]).is_err());
    assert!(ifile_bracket_slice_with_tail(f, None, None, Some(2), &[]).is_err());
    assert!(walk_json(f, ".[].0", &[Some(3)], "i8").is_err());
    assert!(walk_json(f, ".[:].1.[]", &[None, None, None, Some(0)], "ai8").is_err());
    close_handle(f).unwrap();
}

// A slice that fails part way gives back the sub-packets it read.
#[test]
fn a_failed_slice_releases_the_sub_packets_it_read() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_fail");
    let path = dir.join("s.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    let list = parse_schema("ai8").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    let big = format!("[{}]", (0..40_000).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    for json in ["[1, 2, 3]".to_string(), big] {
        write_json_batch(w, &list, &json, level);
        shared_flush_buffer(w).unwrap();
    }
    close_handle(w).unwrap();
    drop(_depth);
    let mut bytes = std::fs::read(&path).unwrap();
    let frames: Vec<usize> = bytes.windows(4).enumerate()
        .filter(|(_, w)| *w == [0x28, 0xb5, 0x2f, 0xfd]).map(|(i, _)| i).collect();
    assert!(frames.len() >= 2, "expected two compressed sub-packets, found {}", frames.len());
    let f0 = frames[1];
    let fhd = bytes[f0 + 4];
    let single_segment = (fhd >> 5) & 1 == 1;
    let fcs = match fhd >> 6 { 0 => single_segment as usize, 1 => 2, 2 => 4, _ => 8 };
    let dict = [0, 1, 2, 4][(fhd & 3) as usize];
    let first_block = f0 + 5 + (!single_segment) as usize + dict + fcs;
    let h = u32::from_le_bytes([bytes[first_block], bytes[first_block + 1], bytes[first_block + 2], 0]);
    assert_eq!(h & 1, 0, "the sub-packet has one block");
    let second_block = first_block + 3 + (h >> 3) as usize;
    bytes[second_block] |= 0b110;
    std::fs::write(&path, &bytes).unwrap();

    let f = open_ifile(&p).unwrap();
    let r = ifile_bracket_slice_with_tail(f, Some(0), Some(40_003), Some(2), &[]);
    assert!(r.is_err(), "a corrupt sub-packet was read");
    let first = with_process_local_slot(f, |local, _| {
        Ok(local.cache.entries.iter().find(|e| e.subpacket_idx == 0).map(|e| e.shm_packet))
    })
    .unwrap()
    .expect("the first sub-packet was cached");
    unsafe { shm::shincref(first) }.unwrap();
    close_handle(f).unwrap();
    let left = unsafe { shm::reference_count(first) }.unwrap();
    shm::release(first).unwrap();
    assert_eq!(left, 1, "the failed slice kept its reference to the first sub-packet");
}

// A value read out of a file is one block, which is how a pool
// releases it.
#[test]
fn an_element_read_from_a_file_is_one_block() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("elem_one_block");
    let path = dir.join("e.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("as")).unwrap();
    let list = parse_schema("as").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    write_json_batch(w, &list, r#"["a string long enough to need its own bytes"]"#, level);
    close_handle(w).unwrap();
    drop(_depth);

    let f = open_ifile(&p).unwrap();
    let got = ifile_bracket_index(f, 0).unwrap();
    let arr = unsafe { &*(got as *const shm_types_crate::Array) };
    let bytes = shm::rel2abs(arr.data).unwrap();
    let block = unsafe { shm::shm_block_size(got) }.unwrap();
    let inside = (bytes as usize) >= (got as usize) && (bytes as usize) < (got as usize) + block;
    shm::shfree(got).unwrap();
    close_handle(f).unwrap();
    assert!(inside, "the element's bytes are in a block of their own");
}

// A numeric list inside a written element keeps its natural alignment.
#[test]
fn numeric_lists_read_from_a_stream_keep_their_natural_alignment() {
    let _shm = crate::own_test_registry();
    for level in [3u8, 0] {
        let dir = TempDir::new(&format!("align_{level}"));
        let path = dir.join("a.idx");
        let p = path.to_str().unwrap().to_string();
        let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
        let w = open_ostream_with_schema(&p, &crate::test_support::root("aaf8")).unwrap();
        let list = parse_schema("aaf8").unwrap();
        let lvl = crate::compression::CompressionLevel::from_u8(level).unwrap();
        write_json_batch(w, &list, "[[1.5], [1.5, 2.5, 3.5], [4.5], [5.5, 6.5]]", lvl);
        close_handle(w).unwrap();
        drop(_depth);

        let want = parse_schema("f8").unwrap().alignment();
        let r = open_istream(&p).unwrap();
        let got = next_subpacket(r).unwrap();
        let outer = unsafe { &*(got as *const shm_types_crate::Array) };
        let elems = shm::rel2abs(outer.data).unwrap() as *const shm_types_crate::Array;
        let mut misaligned = Vec::new();
        for i in 0..outer.size {
            let inner = unsafe { &*elems.add(i) };
            let data = shm::rel2abs(inner.data).unwrap() as usize;
            if data % want != 0 {
                misaligned.push((i, data % want));
            }
        }
        shm::shfree(got).unwrap();
        close_handle(r).unwrap();
        let f = open_ifile(&p).unwrap();
        for i in 0..4 {
            let e = ifile_bracket_index(f, i).unwrap();
            let inner = unsafe { &*(e as *const shm_types_crate::Array) };
            let data = shm::rel2abs(inner.data).unwrap() as usize;
            if data % want != 0 {
                misaligned.push((100 + i as usize, data % want));
            }
            shm::shfree(e).unwrap();
        }
        close_handle(f).unwrap();
        assert!(misaligned.is_empty(), "level {level}: (element, offset mod {want}) {misaligned:?}");
    }
}

#[test]
fn a_cache_of_capacity_zero_holds_nothing() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("cache_zero");
    let path = dir.join("z.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("ai8")).unwrap();
    let list = parse_schema("ai8").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(3).unwrap();
    for json in ["[1, 2]", "[3, 4]", "[5, 6]"] {
        write_json_batch(w, &list, json, level);
        shared_flush_buffer(w).unwrap();
    }
    close_handle(w).unwrap();
    drop(_depth);

    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(0);
    let f = open_ifile(&p).unwrap();
    drop(_cache);
    for i in 0..6 {
        let ptr = ifile_bracket_index(f, i).unwrap();
        assert_eq!(unsafe { *(ptr as *const i64) }, i + 1);
        shm::shfree(ptr).unwrap();
    }
    let held = with_process_local_slot(f, |local, _| Ok(local.cache.entries.len())).unwrap();
    close_handle(f).unwrap();
    assert_eq!(held, 0, "a cache of capacity 0 kept {held} sub-packets");
}

// SLOT-34
#[test]
fn a_slice_caches_only_the_sub_packets_at_its_ends() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("slice_cache_ends");
    let path = dir.join("c.idx");
    write_compressed_runs(&path, 6, 5);
    for (start, stop, step, want, ends) in [
        (Some(2), Some(27), None, (2..27).collect::<Vec<i64>>(), vec![0, 5]),
        (Some(1), Some(29), Some(3), (1..29).step_by(3).collect::<Vec<i64>>(), vec![0, 5]),
        (Some(6), Some(18), None, (6..18).collect::<Vec<i64>>(), vec![1, 3]),
        (Some(7), Some(22), Some(3), (7..22).step_by(3).collect::<Vec<i64>>(), vec![1, 3]),
    ] {
        let f = open_ifile(path.to_str().unwrap()).unwrap();
        let r = ifile_bracket_slice_with_tail(f, start, stop, step, &[]).unwrap();
        let got = unsafe {
            let a = &*(r as *const shm_types_crate::Array);
            std::slice::from_raw_parts(shm::rel2abs(a.data).unwrap() as *const i64, a.size).to_vec()
        };
        shm::shfree(r).unwrap();
        assert_eq!(got, want);
        let mut cached = with_process_local_slot(f, |local, _| {
            Ok(local.cache.entries.iter().map(|e| e.subpacket_idx).collect::<Vec<_>>())
        })
        .unwrap();
        close_handle(f).unwrap();
        cached.sort();
        assert_eq!(cached, ends, "slice {start:?}:{stop:?}:{step:?} cached {cached:?}");
    }
}

fn oracle_bulk_pack_str(
    local: &mut ProcessLocalSlot,
    plan: &[(usize, u64)],
    materialised: &mut std::collections::BTreeMap<usize, SubpacketSrc>,
    elem_width: usize,
    proj_offset: usize,
) -> Result<AbsPtr, MorlocError> {
    let n_out = plan.len();
    let hdr_size = std::mem::size_of::<shm_types_crate::Array>();
    let mut srcs: Vec<(AbsPtr, usize)> = Vec::with_capacity(n_out);
    let mut total_tail: usize = 0;
    let ends = slice_ends(plan.iter().map(|p| p.0));
    for &(sub_k, local_idx) in plan.iter() {
        if !materialised.contains_key(&sub_k) {
            let src = slice_source(local, sub_k, ends)?;
            materialised.insert(sub_k, src);
        }
        let src = materialised.get(&sub_k).unwrap();
        let (n, arr_data) = src.records(elem_width)?;
        assert!((local_idx as usize) < n);
        let elem_src = unsafe { (arr_data as *const u8).add(local_idx as usize * elem_width).add(proj_offset) };
        let str_arr = unsafe { &*(elem_src as *const shm_types_crate::Array) };
        let p = if str_arr.size == 0 { std::ptr::null_mut() } else { src.space().resolve(str_arr.data, str_arr.size)? };
        srcs.push((p, str_arr.size));
        total_tail += str_arr.size;
    }
    let block = shm::shmalloc(hdr_size + n_out * hdr_size + total_tail)?;
    let buf_ptr = unsafe { (block as *mut u8).add(hdr_size) };
    let mut tail_cursor = unsafe { buf_ptr.add(n_out * hdr_size) };
    let mut tail_rel = shm::abs2rel(tail_cursor)?;
    for (k, &(src_data, len)) in srcs.iter().enumerate() {
        let hdr_slot = unsafe { (buf_ptr as *mut shm_types_crate::Array).add(k) };
        unsafe {
            (*hdr_slot).size = len;
            (*hdr_slot).data = if len == 0 { morloc_runtime_types::shm_types::RELNULL } else { tail_rel };
            if len > 0 {
                std::ptr::copy_nonoverlapping(src_data, tail_cursor, len);
                tail_cursor = tail_cursor.add(len);
            }
        }
        tail_rel += len as RelPtr;
    }
    let arr = unsafe { &mut *(block as *mut shm_types_crate::Array) };
    arr.size = n_out;
    arr.data = shm::abs2rel(buf_ptr)?;
    Ok(block)
}

/// The slice by one element plan entry, one deep copy and one
/// consolidate per element, holding every sub-packet it touches.
fn oracle_slice(h: i64, start: Option<i64>, stop: Option<i64>, step: Option<i64>, tail: &[WalkStep]) -> Result<AbsPtr, MorlocError> {
    with_process_local_slot(h, |local, _| {
        ensure_elem_cum(local)?;
        let cum = local.subpacket_elem_cum.clone().unwrap();
        let slice = slice::Slice::new(*cum.last().unwrap_or(&0u64), start, stop, step)?;
        if let (Some((lo, hi)), true) = (slice.unit_range(), tail.is_empty()) {
            let schema = array_schema(&local.elem_schema);
            return slice_runs(local, &unit_runs(&cum, lo, hi)).and_then(|p| require_checked(p, &schema, local.origin));
        }
        let plan: Vec<(usize, u64)> = slice
            .indices()
            .map(|i| locate_elem(&cum, i))
            .collect();
        let (proj_offset, proj_schema) = navigate_static_field_offset(&local.elem_schema, tail)?;
        let elem_width = local.elem_schema.width;
        let mut materialised = std::collections::BTreeMap::new();
        let arr_ptr = shm::shcalloc(1, std::mem::size_of::<shm_types_crate::Array>())?;
        let n_out = plan.len();
        if n_out == 0 {
            let arr = unsafe { &mut *(arr_ptr as *mut shm_types_crate::Array) };
            arr.size = 0;
            arr.data = morloc_runtime_types::shm_types::RELNULL;
            return Ok(arr_ptr);
        }
        if proj_schema.serial_type == SerialType::String {
            let r = oracle_bulk_pack_str(local, &plan, &mut materialised, elem_width, proj_offset);
            materialised.clear();
            shm::shfree(arr_ptr).unwrap();
            return r.and_then(|p| require_checked(p, &array_schema(&proj_schema), local.origin));
        }
        let out_w = proj_schema.width;
        let buf_ptr = shm::shcalloc(n_out, out_w)?;
        let mut parts = vec![buf_ptr];
        let ends = slice_ends(plan.iter().map(|p| p.0));
        for (out_i, &(sub_k, local_idx)) in plan.iter().enumerate() {
            if !materialised.contains_key(&sub_k) {
                materialised.insert(sub_k, slice_source(local, sub_k, ends)?);
            }
            let src = materialised.get(&sub_k).unwrap();
            let (n, records) = src.records(elem_width)?;
            assert!((local_idx as usize) < n);
            unsafe {
                let elem_src = (records as *const u8).add(local_idx as usize * elem_width).add(proj_offset);
                voidstar::deep_copy_alloc(
                    elem_src, (buf_ptr as *mut u8).add(out_i * out_w), &proj_schema, &src.space(),
                    voidstar::CopyAlloc::Recording(&mut parts),
                )?;
            }
        }
        materialised.clear();
        let arr = unsafe { &mut *(arr_ptr as *mut shm_types_crate::Array) };
        arr.size = n_out;
        arr.data = shm::abs2rel(buf_ptr)?;
        let out_schema = array_schema(&proj_schema);
        unsafe { voidstar::consolidate(arr_ptr, &out_schema, &parts) }.and_then(|p| require_checked(p, &out_schema, local.origin))
    })
}

fn slice_json(block: AbsPtr, list: &Schema) -> serde_json::Value {
    serde_json::from_str(&crate::json::voidstar_to_json_string(block, list).unwrap()).unwrap()
}

/// The records of a list block of fixed-width elements, as bytes.
fn slice_record_bytes(block: AbsPtr, width: usize) -> Vec<u8> {
    let a = unsafe { &*(block as *const shm_types_crate::Array) };
    if a.size == 0 {
        return Vec::new();
    }
    unsafe { std::slice::from_raw_parts(shm::rel2abs(a.data).unwrap() as *const u8, a.size * width).to_vec() }
}

/// A strided or field-tail slice holds the same values as the slice by
/// one plan entry and one deep copy per element, for every slice form,
/// element type and tail, compressed or not; fixed-width results match
/// byte for byte.
#[test]
fn a_strided_slice_is_the_slice_copied_element_by_element() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("strided_slice_oracle");
    let sizes = [5usize, 7, 0, 3, 6, 1, 9];
    let n: usize = sizes.iter().sum();
    let elem = |list: &str, i: usize| match list {
        "af8" => format!("{}.5", i),
        "ai4" => format!("{}", i as i64 - 9),
        "as" => format!("\"{}\"", "s".repeat(i % 11)),
        "at3i8f8f8" => format!("[{}, {}.25, {}.5]", i, i, i * 3),
        "at2bf8" => format!("[{}, {}.75]", i % 2 == 0, i),
        "at2sai8" => format!("[\"{}\", [{}]]", "q".repeat(i % 5), (0..i % 4).map(|j| j.to_string()).collect::<Vec<_>>().join(",")),
        "aai8" => format!("[{}]", (0..i % 6).map(|j| (i * 10 + j).to_string()).collect::<Vec<_>>().join(",")),
        _ => format!("{{\"n\": {}.25, \"s\": \"{}\"}}", i, "r".repeat(i * 3 % 13)),
    };
    let tails: &[(&str, &[&str])] = &[
        ("af8", &[""]),
        ("ai4", &[""]),
        ("as", &[""]),
        ("at3i8f8f8", &["", ".0", ".1", ".2"]),
        ("at2bf8", &["", ".0", ".1"]),
        ("at2sai8", &["", ".0", ".1"]),
        ("aai8", &[""]),
        ("am21nf81ss", &["", ".n", ".s"]),
    ];
    let bounds = [None, Some(0), Some(1), Some(4), Some(5), Some(12), Some(17), Some(35), Some(36), Some(80), Some(-1), Some(-3), Some(-14), Some(-100)];
    let steps = [None, Some(1), Some(2), Some(3), Some(7), Some(13), Some(50), Some(-1), Some(-2), Some(-5), Some(-13), Some(-60)];
    let mut forms = 0usize;
    for &(list, tail_strs) in tails {
        let schema = parse_schema(list).unwrap();
        let mut at = 0;
        let batches: Vec<String> = sizes
            .iter()
            .map(|&k| {
                let b = format!("[{}]", (at..at + k).map(|i| elem(list, i)).collect::<Vec<_>>().join(","));
                at += k;
                b
            })
            .collect();
        for level in [0u8, 3] {
            let p = dir.join(format!("{list}-{level}.idx")).to_str().unwrap().to_string();
            write_level_stream(&p, list, level, &batches);
            let f = open_ifile(&p).unwrap();
            assert_eq!(handle_length(f).unwrap(), n as u64);
            let before = live_blocks();
            for tail in tail_strs.iter() {
                let steps_of = || if tail.is_empty() { Vec::new() } else { crate::stream_walk::parse_field_only_tail(tail).unwrap().unwrap() };
                let (_, proj) = navigate_static_field_offset(&schema.parameters[0], &steps_of()).unwrap();
                let out_list = array_schema(&proj);
                for &start in &bounds {
                    for &stop in &bounds {
                        for &step in &steps {
                            let what = format!("{list}{tail} level {level} [{start:?}:{stop:?}:{step:?}]");
                            let want = oracle_slice(f, start, stop, step, &steps_of()).expect(&what);
                            let got = ifile_bracket_slice_with_tail(f, start, stop, step, &steps_of()).expect(&what);
                            assert_eq!(slice_json(got, &out_list), slice_json(want, &out_list), "{what}");
                            if proj.is_fixed_width() {
                                assert_eq!(slice_record_bytes(got, proj.width), slice_record_bytes(want, proj.width), "{what}");
                            }
                            shm::shfree(got).unwrap();
                            shm::shfree(want).unwrap();
                            forms += 1;
                        }
                    }
                }
            }
            let cached = with_process_local_slot(f, |local, _| Ok(local.cache.entries.len())).unwrap();
            assert_eq!(live_blocks(), before + cached, "{list} level {level}: a slice left blocks behind");
            close_handle(f).unwrap();
        }
    }
    assert!(forms > 10000);
    assert!(oracle_slice(1, None, None, Some(0), &[]).is_err());
}

/// A strided or field-tail slice holds, between the sub-packets it
/// reads, no more shared memory than its result and the sub-packets
/// SLOT-34 keeps: each one is released once the walk has passed it.
#[test]
fn a_strided_slice_releases_each_sub_packet_it_has_passed() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("strided_slice_memory");
    let subs = 40usize;
    let k = 4000usize;
    let cases: &[(&str, &str, i64)] = &[
        ("af8", "", 2),
        ("af8", "", -1),
        ("af8", "", 7),
        ("at3i8f8f8", ".1", 1),
        ("as", "", 2),
        ("am21nf81ss", ".s", 3),
        ("am21nf81ss", "", 7),
    ];
    for &(list, tail, step) in cases {
        let elem = |i: usize| match list {
            "af8" => format!("{}.5", i),
            "at3i8f8f8" => format!("[{}, {}.25, 1.5]", i, i),
            "as" => format!("\"{}\"", "s".repeat(10 + i % 20)),
            _ => format!("{{\"n\": {}.25, \"s\": \"{}\"}}", i, "r".repeat(10 + i % 20)),
        };
        let batches: Vec<String> = (0..subs)
            .map(|b| format!("[{}]", (b * k..(b + 1) * k).map(elem).collect::<Vec<_>>().join(",")))
            .collect();
        let p = dir.join(format!("{list}.idx")).to_str().unwrap().to_string();
        write_level_stream(&p, list, 3, &batches);
        let f = open_ifile(&p).unwrap();
        let sub_bytes = with_process_local_slot(f, |local, _| {
            let src = materialize_subpacket(local, 1)?;
            Ok(unsafe { shm::shm_block_size(src.arr_base()) }.unwrap())
        })
        .unwrap();
        let tail_steps = if tail.is_empty() { Vec::new() } else { crate::stream_walk::parse_field_only_tail(tail).unwrap().unwrap() };
        let live = || {
            let mut hist = [0usize; 40];
            shm::live_block_stats(&mut hist).1
        };
        let base = live();
        let peak = std::rc::Rc::new(std::cell::Cell::new(0usize));
        let seen = peak.clone();
        set_slice_run_probe(Some(Box::new(move || seen.set(seen.get().max(live())))));
        let r = ifile_bracket_slice_with_tail(f, None, None, Some(step), &tail_steps);
        set_slice_run_probe(None);
        let r = r.unwrap();
        let out = unsafe { shm::shm_block_size(r) }.unwrap();
        shm::shfree(r).unwrap();
        close_handle(f).unwrap();
        let held = peak.get().saturating_sub(base);
        let flat = !(list == "am21nf81ss" && tail.is_empty());
        let bound = if flat { out } else { 4 * out } + 3 * sub_bytes + (64 << 10);
        assert!(peak.get() > 0, "{list}{tail} step {step}: the probe never ran");
        assert!(held <= bound, "{list}{tail} step {step}: held {held} bytes between sub-packets; result {out}, sub-packet {sub_bytes}");
    }
}

// FMT-10
#[test]
fn a_str_that_is_not_text_fails_every_read_of_a_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("not_text");
    let path = dir.join("t.idx");
    let p = path.to_str().unwrap().to_string();
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let w = open_ostream_with_schema(&p, &crate::test_support::root("as")).unwrap();
    let list = parse_schema("as").unwrap();
    let level = crate::compression::CompressionLevel::from_u8(0).unwrap();
    write_json_batch(w, &list, r#"["okay", "xyzQxyz", "fine"]"#, level);
    close_handle(w).unwrap();
    drop(_depth);
    let mut bytes = std::fs::read(&path).unwrap();
    let at = bytes.windows(7).position(|w| w == b"xyzQxyz").unwrap();
    bytes[at + 3] = 0xff;
    std::fs::write(&path, &bytes).unwrap();

    let f = open_ifile(&p).unwrap();
    let slice = ifile_bracket_slice_with_tail(f, Some(0), Some(3), None, &[]).map(|r| shm::shfree(r));
    let index = ifile_bracket_index(f, 1).map(|r| shm::shfree(r));
    let fine = ifile_bracket_index(f, 2).map(|r| shm::shfree(r));
    close_handle(f).unwrap();
    let s = open_istream(&p).unwrap();
    let next = next_subpacket(s).map(|r| shm::shfree(r));
    close_handle(s).unwrap();
    for (what, r) in [("slice", slice), ("index", index), ("next", next)] {
        let e = r.err().unwrap_or_else(|| panic!("{what} read a Str that is not text"));
        assert!(e.to_string().contains("not valid UTF-8"), "{what}: {e}");
    }
    assert!(fine.is_ok(), "a text element failed: {fine:?}");
}

/// `n` compressed sub-packets of `k` consecutive i64s each, from 0.
fn write_compressed_runs(path: &std::path::Path, n: i64, k: i64) {
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(0);
    let json: Vec<String> = (0..n)
        .map(|b| format!("[{}]", (b * k..(b + 1) * k).map(|i| i.to_string()).collect::<Vec<_>>().join(",")))
        .collect();
    crate::test_support::write_stream(path, "ai8", 3, &json);
}

/// The i64s of one `@next` batch, freeing it; empty at the end.
fn next_ints(h: i64) -> Vec<i64> {
    let arr = next_subpacket(h).unwrap();
    let a = unsafe { &*(arr as *const shm_types_crate::Array) };
    let out = if a.size == 0 {
        Vec::new()
    } else {
        let data = shm::rel2abs(a.data).unwrap() as *const i64;
        (0..a.size).map(|i| unsafe { *data.add(i) }).collect()
    };
    shm::shfree(arr).unwrap();
    out
}

/// ZIP-10: compressed sub-packets read with `@next` (both the copying
/// and the in-place path) are decoded ahead and come back in order.
#[test]
fn compressed_sub_packets_decoded_ahead_are_read_in_order() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_order");
    let path = dir.join("a.idx");
    write_compressed_runs(&path, 40, 100);
    let p = path.to_str().unwrap();
    let h = open_istream(p).unwrap();
    let mut got = next_ints(h);
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    loop {
        let mut batch = Vec::new();
        shared_next_with(h, &mut |data, _| {
            let a = unsafe { &*(data as *const shm_types_crate::Array) };
            if a.size > 0 {
                let d = shm::rel2abs(a.data).unwrap() as *const i64;
                batch = (0..a.size).map(|i| unsafe { *d.add(i) }).collect();
            }
        })
        .unwrap();
        if batch.is_empty() {
            break;
        }
        got.extend(batch);
        got.extend(next_ints(h));
    }
    close_handle(h).unwrap();
    assert!(held > 0, "the first compressed read decoded nothing ahead");
    assert_eq!(got, (0..4000).collect::<Vec<i64>>());
}

/// SLOT-27: a block handed back after the pool decoded it is the cache's
/// alone: memory the reader allocates between batches never shares it,
/// so every batch reads back as written.
#[test]
fn batches_read_in_place_beside_other_allocations_read_back_as_written() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_recycle");
    let path = dir.join("r.idx");
    write_compressed_runs(&path, 60, 3000);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let mut got: Vec<i64> = Vec::new();
    let mut other = Vec::new();
    loop {
        let mut batch = Vec::new();
        shared_next_with(h, &mut |data, _| {
            let a = unsafe { &*(data as *const shm_types_crate::Array) };
            if a.size > 0 {
                let d = shm::rel2abs(a.data).unwrap() as *const i64;
                batch = (0..a.size).map(|i| unsafe { *d.add(i) }).collect();
            }
        })
        .unwrap();
        if batch.is_empty() {
            break;
        }
        got.extend(batch);
        let b = shm::shmalloc(3000 * 8 + 64).unwrap();
        unsafe { std::ptr::write_bytes(b, 0xab, 3000 * 8 + 64) };
        other.push(b);
    }
    close_handle(h).unwrap();
    for b in other {
        shm::shfree(b).unwrap();
    }
    assert_eq!(got, (0..180000).collect::<Vec<i64>>());
}

/// ZIP-10: threads sharing one cursor each read distinct sub-packets,
/// so every element is read exactly once, whatever each decoded ahead;
/// what they decoded ahead stays within the handle's cache bound.
#[test]
fn readers_sharing_a_cursor_read_each_sub_packet_once() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_shared");
    let path = dir.join("s.idx");
    write_compressed_runs(&path, 200, 50);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let readers: Vec<_> = (0..4)
        .map(|_| {
            std::thread::spawn(move || {
                let mut mine = Vec::new();
                loop {
                    let b = next_ints(h);
                    if b.is_empty() {
                        return mine;
                    }
                    mine.extend(b);
                }
            })
        })
        .collect();
    let mut all: Vec<i64> = readers.into_iter().flat_map(|r| r.join().unwrap()).collect();
    let held = PROCESS_LOCAL_SLOTS.lock().as_ref().and_then(|m| m.get(&h).map(|s| s.cache_bytes.load(std::sync::atomic::Ordering::Relaxed)));
    close_handle(h).unwrap();
    all.sort();
    assert_eq!(all, (0..10000).collect::<Vec<i64>>());
    assert!(held.unwrap_or(0) <= DEFAULT_IFILE_CACHE_BYTES);
}

/// ZIP-10, SHM-7: sub-packets decoded ahead inside an eval are the
/// cache's, not the eval's: the arena ending leaves them, and they are
/// read after it.
#[test]
fn an_arena_ending_leaves_the_sub_packets_decoded_ahead() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_arena");
    let path = dir.join("r.idx");
    write_compressed_runs(&path, 8, 10);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let g = crate::eval_arena::enter().unwrap();
    let first = next_ints(h);
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    drop(g);
    let mut got = first;
    loop {
        let b = next_ints(h);
        if b.is_empty() {
            break;
        }
        got.extend(b);
    }
    close_handle(h).unwrap();
    assert!(held > 0, "nothing was decoded ahead");
    assert_eq!(got, (0..80).collect::<Vec<i64>>());
}

/// ZIP-10, SLOT-6: with the cache disabled nothing is decoded ahead.
#[test]
fn a_disabled_cache_decodes_nothing_ahead() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_zero");
    let path = dir.join("z.idx");
    write_compressed_runs(&path, 6, 10);
    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(0);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    drop(_cache);
    let got = next_ints(h);
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    close_handle(h).unwrap();
    assert_eq!(got, (0..10).collect::<Vec<i64>>());
    assert_eq!(held, 0, "a disabled cache decoded {held} sub-packets ahead");
}

/// ZIP-10: putting the cursor back drops what was decoded ahead, and the
/// stream reads the same again.
#[test]
fn a_reset_cursor_reads_the_stream_again() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_reset");
    let path = dir.join("t.idx");
    write_compressed_runs(&path, 10, 10);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let first = next_ints(h);
    reset_istream_cursor(h).unwrap();
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    let mut got = Vec::new();
    loop {
        let b = next_ints(h);
        if b.is_empty() {
            break;
        }
        got.extend(b);
    }
    close_handle(h).unwrap();
    assert_eq!(first, (0..10).collect::<Vec<i64>>());
    assert_eq!(held, 0, "a reset kept what was decoded ahead");
    assert_eq!(got, (0..100).collect::<Vec<i64>>());
}

/// Read `h` to its end with `@next`, under the frame-decoding test hook.
fn read_all_hooked(h: i64, hook: &crate::compression::FrameSpawnHook) -> Vec<i64> {
    crate::compression::set_frame_spawn_hook(Some(hook.clone()));
    let mut got = Vec::new();
    loop {
        let b = next_ints(h);
        if b.is_empty() {
            break;
        }
        got.extend(b);
    }
    crate::compression::set_frame_spawn_hook(None);
    got
}

/// ZIP-10: with every frame-decoding thread refused, each `@next`
/// decodes its sub-packet of several frames on the calling thread.
#[test]
fn a_refused_frame_worker_narrows_the_synchronous_decode() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("refused_sync");
    let path = dir.join("r.idx");
    write_compressed_runs(&path, 3, 300_000);
    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(0);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    drop(_cache);
    let hook = crate::compression::FrameSpawnHook { refuse: true, ..Default::default() };
    let got = read_all_hooked(h, &hook);
    close_handle(h).unwrap();
    assert_eq!(got, (0..900_000).collect::<Vec<i64>>());
    if crate::compression::frame_workers() >= 2 {
        assert!(hook.spawns.load(std::sync::atomic::Ordering::Relaxed) >= 3, "the decode asked for no thread");
    }
}

/// ZIP-10: a claim `@next` decodes itself asks for a thread per frame
/// beyond its own, up to the frame workers.
#[test]
fn a_claim_decoded_on_the_reader_uses_every_frame_worker() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("sync_width");
    let path = dir.join("w.idx");
    write_compressed_runs(&path, 1, 1_200_000);
    let _cache = crate::test_support::IFILE_CACHE_BYTES.set(0);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    drop(_cache);
    let hook = crate::compression::FrameSpawnHook::default();
    let got = read_all_hooked(h, &hook);
    close_handle(h).unwrap();
    assert_eq!(got, (0..1_200_000).collect::<Vec<i64>>());
    let frames = 5;
    let (decodes, spawns) = (hook.decodes.load(std::sync::atomic::Ordering::Relaxed), hook.spawns.load(std::sync::atomic::Ordering::Relaxed));
    if crate::compression::frame_workers() >= 2 {
        assert_eq!(decodes, 1);
        assert_eq!(spawns, crate::compression::frame_workers().min(frames) - 1);
    }
}

/// ZIP-10, SLOT-27: with every frame-decoding thread refused, a pass
/// decoded ahead decodes on its own thread and the stream reads in order.
#[test]
fn a_refused_frame_worker_narrows_a_pass_decoded_ahead() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("refused_ahead");
    let path = dir.join("r.idx");
    write_compressed_runs(&path, 40, 100);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let hook = crate::compression::FrameSpawnHook { refuse: true, ..Default::default() };
    let got = read_all_hooked(h, &hook);
    close_handle(h).unwrap();
    assert_eq!(got, (0..4000).collect::<Vec<i64>>());
    if crate::compression::frame_workers() >= 2 {
        assert!(hook.spawns.load(std::sync::atomic::Ordering::Relaxed) > 0, "no pass asked for a thread");
    }
}

/// ZIP-10, SLOT-27: a pass takes sub-packets up to twice as many frames
/// as frame workers, and each pass asks for `ahead_workers() - 1`
/// threads beside its own.
#[test]
fn a_pass_holds_twice_the_frame_workers_in_frames_and_decodes_on_two() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_width");
    let path = dir.join("w.idx");
    write_compressed_runs(&path, 60, 10);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let first = next_ints(h);
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    let hook = crate::compression::FrameSpawnHook::default();
    let rest = read_all_hooked(h, &hook);
    close_handle(h).unwrap();
    let fw = crate::compression::frame_workers();
    assert_eq!(first, (0..10).collect::<Vec<i64>>());
    assert_eq!(rest, (10..600).collect::<Vec<i64>>());
    assert_eq!(crate::compression::ahead_workers(), fw.min(2));
    if fw >= 2 {
        assert_eq!(held, (2 * fw).min(AHEAD_MAX_SUBPACKETS).min(59));
        let (decodes, spawns) = (hook.decodes.load(std::sync::atomic::Ordering::Relaxed), hook.spawns.load(std::sync::atomic::Ordering::Relaxed));
        assert!(decodes > 0, "no pass decoded on more than one thread");
        assert_eq!(spawns, decodes * (crate::compression::ahead_workers() - 1));
    }
}

/// ZIP-10, SLOT-26: one process serving requests in turn, as a daemon
/// does, each request an arena of its own, reads two compressed streams
/// one after the other and then the first again; each reads in order.
#[test]
fn requests_in_turn_read_two_compressed_streams_in_order() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_in_turn");
    let (pa, pb) = (dir.join("a.idx"), dir.join("b.idx"));
    write_compressed_runs(&pa, 30, 40);
    write_compressed_runs(&pb, 20, 90);
    let request = |p: &std::path::Path, stop: usize| {
        let g = crate::eval_arena::enter().unwrap();
        let h = open_istream(p.to_str().unwrap()).unwrap();
        let mut got = Vec::new();
        for _ in 0..stop {
            let b = next_ints(h);
            if b.is_empty() {
                break;
            }
            got.extend(b);
        }
        close_handle(h).unwrap();
        drop(g);
        got
    };
    assert_eq!(request(&pa, usize::MAX), (0..1200).collect::<Vec<i64>>());
    assert_eq!(request(&pb, 7), (0..630).collect::<Vec<i64>>());
    assert_eq!(request(&pb, usize::MAX), (0..1800).collect::<Vec<i64>>());
    assert_eq!(request(&pa, usize::MAX), (0..1200).collect::<Vec<i64>>());
}

/// ZIP-10, SLOT-26: two streams in one process, one read slowly, each
/// decode ahead in their own slot and read back in order.
#[test]
fn two_streams_read_at_different_speeds_each_read_in_order() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_two_speeds");
    let (pa, pb) = (dir.join("a.idx"), dir.join("b.idx"));
    write_compressed_runs(&pa, 50, 40);
    write_compressed_runs(&pb, 30, 70);
    let ha = open_istream(pa.to_str().unwrap()).unwrap();
    let hb = open_istream(pb.to_str().unwrap()).unwrap();
    let read = |h: i64, pause: std::time::Duration| {
        std::thread::spawn(move || {
            let mut got = Vec::new();
            loop {
                let b = next_ints(h);
                if b.is_empty() {
                    return got;
                }
                got.extend(b);
                std::thread::sleep(pause);
            }
        })
    };
    let fast = read(ha, std::time::Duration::ZERO);
    let slow = read(hb, std::time::Duration::from_millis(3));
    let (a, b) = (fast.join().unwrap(), slow.join().unwrap());
    close_handle(ha).unwrap();
    close_handle(hb).unwrap();
    assert_eq!(a, (0..2000).collect::<Vec<i64>>());
    assert_eq!(b, (0..2100).collect::<Vec<i64>>());
}

/// ZIP-10, SLOT-27: resetting the cursor partway through a stream, while
/// a pass may run, drops what was decoded ahead and reads it all again.
#[test]
fn a_cursor_reset_mid_stream_reads_the_stream_again() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ahead_reset_mid");
    let path = dir.join("m.idx");
    write_compressed_runs(&path, 40, 50);
    let h = open_istream(path.to_str().unwrap()).unwrap();
    let mut first = Vec::new();
    for _ in 0..17 {
        first.extend(next_ints(h));
    }
    reset_istream_cursor(h).unwrap();
    let held = with_process_local_slot(h, |local, _| Ok(local.cache.ahead.len() + local.cache.job.as_ref().map_or(0, |j| j.picks.len()))).unwrap();
    let mut got = Vec::new();
    loop {
        let b = next_ints(h);
        if b.is_empty() {
            break;
        }
        got.extend(b);
    }
    close_handle(h).unwrap();
    assert_eq!(first, (0..850).collect::<Vec<i64>>());
    assert_eq!(held, 0, "a reset kept what was decoded ahead");
    assert_eq!(got, (0..2000).collect::<Vec<i64>>());
}

/// ZIP-10: a batch of 8 MiB or more whose walk reads little of it (short
/// names beside long byte arrays) is walked on the calling thread after
/// its root is rebased, and reads back as written by both `@next` paths.
#[test]
fn a_large_batch_walked_on_the_calling_thread_reads_back_as_written() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("serial_walk");
    let list = "at2sau1";
    let schema = parse_schema(list).unwrap();
    let (n, len) = (1100, 8000);
    let rows = format!(
        "[{}]",
        (0..n)
            .map(|i| format!("[\"r{i}\",[{}]]", (0..len).map(|j| ((i + j) % 251).to_string()).collect::<Vec<_>>().join(",")))
            .collect::<Vec<_>>()
            .join(",")
    );
    let want = crate::json::voidstar_to_json_string(crate::json::read_json_with_schema(&rows, &schema).unwrap(), &schema).unwrap();
    for level in [0u8, 3] {
        let p = dir.join(format!("l{level}.idx")).to_str().unwrap().to_string();
        let w = open_ostream_with_schema(&p, &crate::test_support::root(list)).unwrap();
        let v = crate::json::read_json_with_schema(&rows, &schema).unwrap();
        assert!(crate::voidstar::flatten_to_buffer(v, &schema).unwrap().len() >= 8 << 20);
        write_subpacket(w, crate::compression::CompressionLevel::from_u8(level).unwrap(), v).unwrap();
        shm::shfree(v).unwrap();
        close_handle(w).unwrap();
        let a = open_istream(&p).unwrap();
        let c = next_subpacket(a).unwrap();
        let copied = crate::json::voidstar_to_json_string(c, &schema).unwrap();
        shm::shfree(c).unwrap();
        close_handle(a).unwrap();
        let b = open_istream(&p).unwrap();
        let mut in_place = String::new();
        shared_next_with(b, &mut |data, space| in_place = batch_json(data, space, &schema)).unwrap();
        close_handle(b).unwrap();
        assert!(copied == want, "level {level}: copied");
        assert!(in_place == want, "level {level}: in place");
    }
}

/// A batch of strings large enough that relocation and the in-place
/// check walk it on several threads reads back as written, from a
/// compressed and an uncompressed file, by both `@next` paths.
#[test]
fn a_large_batch_walked_in_parallel_reads_back_as_written() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("par_walk");
    let list = "as";
    let schema = parse_schema(list).unwrap();
    let n = 400_000 + 7;
    let rows = format!("[{}]", (0..n).map(|i| format!("\"{}\"", "x".repeat(i % 13))).collect::<Vec<_>>().join(","));
    for level in [0u8, 3] {
        let p = dir.join(format!("l{level}.idx")).to_str().unwrap().to_string();
        let w = open_ostream_with_schema(&p, &crate::test_support::root(list)).unwrap();
        write_json_batch(w, &schema, &rows, crate::compression::CompressionLevel::from_u8(level).unwrap());
        close_handle(w).unwrap();
        let a = open_istream(&p).unwrap();
        let c = next_subpacket(a).unwrap();
        let copied = crate::json::voidstar_to_json_string(c, &schema).unwrap();
        shm::shfree(c).unwrap();
        close_handle(a).unwrap();
        let b = open_istream(&p).unwrap();
        let mut in_place = String::new();
        shared_next_with(b, &mut |data, space| in_place = batch_json(data, space, &schema)).unwrap();
        close_handle(b).unwrap();
        let want = crate::json::voidstar_to_json_string(crate::json::read_json_with_schema(&rows, &schema).unwrap(), &schema).unwrap();
        assert_eq!(copied, want, "level {level}: copied");
        assert_eq!(in_place, want, "level {level}: in place");
    }
}

/// The in-place check of a large batch, walked on the calling thread and
/// on several, still rejects one pointer that leaves the payload near its
/// end.
#[test]
fn a_parallel_check_rejects_a_pointer_out_of_its_payload() {
    let _shm = crate::own_test_registry();
    let list = "as";
    let schema = parse_schema(list).unwrap();
    for n in [400_000, 500_000] {
        let rows = format!("[{}]", (0..n).map(|i| format!("\"{}\"", "y".repeat(1 + i % 5))).collect::<Vec<_>>().join(","));
        let v = crate::json::read_json_with_schema(&rows, &schema).unwrap();
        let bytes = crate::voidstar::flatten_to_buffer(v, &schema).unwrap();
        shm::shfree(v).unwrap();
        crate::voidstar::check_in_place(&bytes, &schema, 0, crate::origin::Origin::Outside).unwrap();
        let mut bad = bytes.clone();
        // the data pointer of element n - 3, a String header after the root
        let elem = std::mem::size_of::<shm_types_crate::Array>() + (n - 3) * std::mem::size_of::<shm_types_crate::Array>();
        let at = elem + std::mem::size_of::<usize>();
        bad[at..at + 8].copy_from_slice(&(bytes.len() as i64 + 64).to_le_bytes());
        assert!(crate::voidstar::check_in_place(&bad, &schema, 0, crate::origin::Origin::Outside).is_err(), "a pointer past the payload passed the check");
    }
}

/// DATA_PACKET file: a single voidstar packet (no STREAM header,
/// no footer). The IFile dispatch treats the whole file as one
/// sub-packet and exercises bracket index + slice + length over
/// the file's payload via the file resolver (zero-copy).
#[test]
fn ifile_data_packet_zero_copy() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_data");
    let path = dir.join("ints-data.idx");

    // build_int_voidstar_subpacket produces a self-contained
    // DATA_PACKET (header + metadata + voidstar [Int64] payload).
    // Writing it directly to disk yields a valid DATA_PACKET file.
    let values: Vec<i64> = (100..110).collect();
    let bytes = build_int_voidstar_subpacket(&values);
    std::fs::write(&path, &bytes).unwrap();

    let handle = open_ifile(path.to_str().unwrap()).unwrap();
    assert_eq!(handle_length(handle).unwrap(), values.len() as u64);

    // Bracket index across the whole array.
    for (i, &expected) in values.iter().enumerate() {
        let ptr = ifile_bracket_index(handle, i as i64).unwrap();
        let v = unsafe { *(ptr as *const i64) };
        assert_eq!(v, expected, "DATA_PACKET .[{}] = {} expected {}", i, v, expected);
        shm::shfree(ptr).unwrap();
    }
    // Negative index wraps.
    let ptr = ifile_bracket_index(handle, -1).unwrap();
    assert_eq!(unsafe { *(ptr as *const i64) }, 109);
    shm::shfree(ptr).unwrap();

    // Slice within the file.
    let ptr = ifile_bracket_slice_with_tail(handle, Some(2), Some(5), None, &[]).unwrap();
    let arr = unsafe { &*(ptr as *const shm_types_crate::Array) };
    assert_eq!(arr.size, 3);
    let data = shm::rel2abs(arr.data).unwrap();
    for i in 0..3 {
        let v = unsafe { *((data as *const i64).add(i)) };
        assert_eq!(v, 102 + i as i64);
    }
    // One free: a slice is one block, its element data included.
    shm::shfree(ptr).unwrap();

    // Out-of-bounds errors cleanly.
    assert!(ifile_bracket_index(handle, 20).is_err());

    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
}

/// Group pattern `.(.[];.[])` against `[i64]`: the walker
/// materialises a Tuple2 with (arr[i], arr[j]) in one call. This
/// is the tuple-returning mode required by
/// `PatternAccessible.__extract_pattern__` for group accessors.
#[test]
fn ifile_group_pattern_returns_tuple() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_group");
    let path = dir.join("ints-group.idx");

    let sub: &[i64] = &[10, 20, 30, 40, 50];
    let bytes = build_stream_file("i8", &[sub]);
    std::fs::write(&path, &bytes).unwrap();

    let handle = open_ifile(path.to_str().unwrap()).unwrap();

    let arg = |v: i64| crate::intrinsics::IFileWalkArg {
        has: 1, _pad: [0u8; 7], value: v,
    };
    let args = [arg(1), arg(3)];
    let ptr = ifile_walk(handle, ".(.[];.[])", &args)
        .expect("group walk failed");

    // Result is a Tuple2 (Sint64, Sint64). Voidstar tuple layout
    // packs the two 8-byte fields contiguously at offsets 0 and 8.
    let slot0 = unsafe { *(ptr as *const i64) };
    let slot1 = unsafe { *((ptr as *const u8).add(8) as *const i64) };
    assert_eq!(slot0, 20, "tuple slot 0 should be arr[1] = 20");
    assert_eq!(slot1, 40, "tuple slot 1 should be arr[3] = 40");

    shm::shfree(ptr).unwrap();
    close_handle(handle).unwrap();
    let _ = std::fs::remove_file(&path);
}

// Fork a child that exits immediately and reap it, returning its
// now-dead pid (guaranteed to be ESRCH until the OS reuses it).
fn reap_dead_child_pid() -> u32 {
    let child = crate::test_support::fork_child(60, || true);
    let pid = child.pid();
    child.wait();
    pid as u32
}

/// A stale or corrupt @stdin claim must be reclaimed at open time so a
/// fresh open succeeds instead of wedging with "already open", while a
/// LIVE self-owned claim must still error. (@stdin is an IStream, so the
/// reclaim skips OStream finalize and needs no nexus RPC.) Fails without
/// the open-time self-heal (try_reclaim_stale_stdio_claim).
#[test]
fn stdio_stale_or_corrupt_claim_is_reclaimed() {
    use std::sync::atomic::Ordering;
    let _shm = crate::own_test_registry();
    registry_bootstrap().unwrap();
    let claim = stdio_claim_slot(STDIO_KIND_STDIN).expect("registry attached");

    // Corrupt claim: the handle unpacks to an out-of-range slot (60000
    // exceeds the default slot count). A fresh open reclaims the garbage.
    claim.store(pack_handle(1, 60000), Ordering::Release);
    let hc = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as"))
        .expect("corrupt @stdin claim should be reclaimed");
    close_handle(hc).unwrap();

    // Live self-owned claim: a genuine double-open must still error.
    let h1 = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as")).unwrap();
    assert!(
        open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as")).is_err(),
        "a live self-owned @stdin claim must still error",
    );

    // Dead owner: mark the slot's opener pid as a reaped (dead) child;
    // the next open must detect the dead owner, reclaim, and succeed.
    let (_g, idx) = unpack_handle(h1);
    let dead_pid = reap_dead_child_pid();
    let slot = slot_ref(idx).unwrap();
    slot.opener_pid.set(dead_pid);
    slot.opener_pid_start_time.set(0);
    let h2 = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as"))
        .expect("dead-owner @stdin claim should be reclaimed");
    close_handle(h2).unwrap();
}

/// A stdio claim opened in a pool dispatch with no call id set and left
/// open is released by the post-dispatch reclaim, so the next open
/// succeeds.
#[test]
fn stdio_claim_left_open_by_a_pool_dispatch_is_reclaimed() {
    use std::sync::atomic::Ordering;
    let _shm = crate::own_test_registry();
    registry_bootstrap().unwrap();
    let claim = stdio_claim_slot(STDIO_KIND_STDIN).expect("registry attached");
    let prev = set_current_call_id(CALL_ID_NO_SWEEP);

    let _leaked = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as")).unwrap();
    pool_reclaim_stdio_after_dispatch();
    assert_eq!(claim.load(Ordering::Acquire), STDIO_UNCLAIMED, "the leaked claim was not reclaimed");

    let h = open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, &crate::test_support::root("as"))
        .expect("@stdin should open after the reclaim");
    close_handle(h).unwrap();
    set_current_call_id(prev);
}

/// Trim a sub-packet's payload to its first `keep` bytes, as a writer
/// that does not pad payloads would have emitted it.
fn unpadded(mut packet: Vec<u8>, keep: usize) -> Vec<u8> {
    let mut h = PacketHeader::from_bytes(packet[..PKT_HEADER_SIZE].try_into().unwrap()).unwrap();
    packet.truncate(PKT_HEADER_SIZE + h.offset as usize + keep);
    h.length = keep as u64;
    packet[..PKT_HEADER_SIZE].copy_from_slice(&h.to_bytes());
    packet
}

/// A sub-packet whose payload is not 8-aligned in the file -- written
/// before payloads were padded, or joined by @concat after one that
/// was not -- reads back through every reader.
#[test]
fn unaligned_subpacket_reads_back() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_unaligned");
    let path = dir.join("unaligned.stream");
    let path = path.to_str().unwrap();

    // One element: a 16-byte header, one 16-byte string slot, 3 bytes.
    let first = unpadded(build_str_voidstar_subpacket(&["abc"]), 16 + 16 + 3);
    let second = build_str_voidstar_subpacket(&["de", "", "fghij"]);
    let list = parse_schema("as").unwrap();
    let bytes = build_stream_file_from("as", vec![first.clone(), second], &[1, 3]);
    let second_at = make_stream_header_block(&crate::test_support::root("as")).unwrap().len() + first.len();
    let second_meta = PacketHeader::from_bytes(
        bytes[second_at..second_at + PKT_HEADER_SIZE].try_into().unwrap(),
    ).unwrap().offset as usize;
    assert_ne!((second_at + PKT_HEADER_SIZE + second_meta) % 8, 0, "fixture must be misaligned");
    std::fs::write(path, &bytes).unwrap();

    let render = |p: AbsPtr| {
        let s = crate::json::voidstar_to_json_string(p, &list).unwrap();
        shm::shfree(p).unwrap();
        s
    };
    let r = open_istream(path).unwrap();
    let mut frames = Vec::new();
    while let Some(p) = shared_next_frame(r).unwrap() {
        frames.push(render(p));
    }
    let _ = shared_discard_handle(r);
    assert_eq!(frames, vec![r#"["abc"]"#, r#"["de","","fghij"]"#]);

    assert_eq!(render(shared_load_stream_file_as_array(path, Some(&crate::test_support::root("as"))).unwrap()), r#"["abc","de","","fghij"]"#);

    let f = open_ifile(path).unwrap();
    let arg = crate::intrinsics::IFileWalkArg::opt;
    let one = ifile_walk(f, ".[]", &[arg(Some(3))]).unwrap();
    let elem = parse_schema("s").unwrap();
    assert_eq!(crate::json::voidstar_to_json_string(one, &elem).unwrap(), r#""fghij""#);
    shm::shfree(one).unwrap();
    let run = ifile_walk(f, ".[:]", &[arg(Some(1)), arg(Some(4)), arg(None)]).unwrap();
    assert_eq!(render(run), r#"["de","","fghij"]"#);
    close_handle(f).unwrap();
}

#[test]
fn a_failed_publish_frees_the_blocks_the_slot_never_took() {
    let _shm = crate::own_test_registry();
    let live = || shm::live_block_stats(&mut [0usize; 64]).0;
    let before = live();
    let taken;
    {
        let mut pending = Unpublished::default();
        let _left = pending.hold(shm_copy_bytes(b"left behind").unwrap());
        let held = pending.hold(shm_copy_bytes(b"taken").unwrap());
        taken = pending.own(held);
    }
    assert_eq!(live(), before + 1);
    shm::shfree(shm::rel2abs(taken).unwrap()).unwrap();
    shm::forget_held_references();
}

#[test]
fn loading_a_stream_file_as_another_type_is_refused() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stream_test_retype");
    let path = dir.join("strs.stream");
    let path = path.to_str().unwrap();
    let sub = build_str_voidstar_subpacket(&["ab", "cd"]);
    std::fs::write(path, build_stream_file_from("as", vec![sub], &[2])).unwrap();

    let err = shared_load_stream_file_as_array(path, Some(&crate::test_support::root("af8"))).unwrap_err();
    assert!(err.to_string().contains("schema mismatch"), "{err}");
    let p = shared_load_stream_file_as_array(path, Some(&crate::test_support::root("as"))).unwrap();
    shm::shfree(p).unwrap();
}

#[test]
fn append_to_a_saved_value_of_another_type_says_it_holds_a_single_value() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("append_saved");
    let path = dir.join("saved.idx");
    std::fs::write(&path, build_int_voidstar_subpacket(&[1, 2])).unwrap();
    let before = std::fs::read(&path).unwrap();
    for list in ["ai8", "as"] {
        let e = append_to_path(path.to_str().unwrap(), &crate::test_support::root(list)).unwrap_err().to_string();
        assert!(e.contains("holds a single value"), "{list}: {e}");
    }
    assert_eq!(std::fs::read(&path).unwrap(), before);
}

fn fixed_list_subpacket(list_schema: &str, width: usize, bytes: &[u8]) -> Vec<u8> {
    use morloc_runtime_types::packet::{METADATA_BLOCK_ALIGNMENT, METADATA_HEADER_MAGIC, METADATA_TYPE_SCHEMA_STRING};
    let schema_len = list_schema.len() + 1;
    let meta_len = (8 + schema_len).div_ceil(METADATA_BLOCK_ALIGNMENT) * METADATA_BLOCK_ALIGNMENT;
    let mut payload = vec![0u8; 64 + bytes.len()];
    payload[0..8].copy_from_slice(&((bytes.len() / width) as u64).to_le_bytes());
    payload[8..16].copy_from_slice(&(encode_relptr(0, 64) as i64).to_le_bytes());
    payload[64..].copy_from_slice(bytes);
    let mut hdr = PacketHeader::data_mesg(VOIDSTAR, payload.len() as u64);
    hdr.offset = meta_len as u32;
    let mut packet = hdr.to_bytes().to_vec();
    let mut meta = vec![0u8; meta_len];
    meta[0..3].copy_from_slice(&METADATA_HEADER_MAGIC);
    meta[3] = METADATA_TYPE_SCHEMA_STRING;
    meta[4..8].copy_from_slice(&(schema_len as u32).to_le_bytes());
    meta[8..8 + list_schema.len()].copy_from_slice(list_schema.as_bytes());
    packet.extend_from_slice(&meta);
    packet.extend_from_slice(&payload);
    packet
}

// WIRE-10, WIRE-15
#[test]
fn an_ifile_byte_that_names_nothing_is_refused() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("ifile-tags");
    let arg = crate::intrinsics::IFileWalkArg::opt;
    for (list, bytes, good) in [
        ("ae21A1B", [0u8, 4, 1], r#"["A"]"#),
        ("aA4ACGT", [b'A', b'N', b'C'], r#""A""#),
    ] {
        let path = dir.join(format!("{}.idx", &list[1..2]));
        std::fs::write(&path, build_stream_file_from(list, vec![fixed_list_subpacket(list, 1, &bytes)], &[3])).unwrap();
        let f = open_ifile(path.to_str().unwrap()).unwrap();
        assert!(ifile_bracket_index(f, 1).is_err(), "{list}: bracket index");
        assert!(ifile_bracket_slice_with_tail(f, Some(0), Some(3), None, &[]).is_err(), "{list}: bracket slice");
        assert!(ifile_bracket_slice_with_tail(f, Some(1), Some(3), Some(2), &[]).is_err(), "{list}: stepped slice");
        assert!(ifile_bracket_slice_with_tail(f, None, None, Some(-1), &[]).is_err(), "{list}: reversed slice");
        assert!(ifile_walk(f, ".[:]", &[arg(Some(1)), arg(Some(2)), arg(None)]).is_err(), "{list}: walk slice");
        let ok = ifile_bracket_slice_with_tail(f, Some(0), Some(1), None, &[]).unwrap();
        let schema = parse_schema(list).unwrap();
        assert_eq!(crate::json::voidstar_to_json_string(ok, &schema).unwrap(), good, "{list}");
        shm::shfree(ok).unwrap();
        let one = ifile_bracket_index(f, 0).unwrap();
        shm::shfree(one).unwrap();
        close_handle(f).unwrap();
    }
    for list in ["am21ke21A1B1ss", "am21kA2AB1ss"] {
        let tag_b = if list.contains("A2AB") { b'B' } else { 1 };
        let bad = if list.contains("A2AB") { b'N' } else { 4 };
        let mut recs = vec![0u8; 3 * 24];
        for (i, t) in [tag_b, bad, tag_b].into_iter().enumerate() {
            recs[i * 24] = t;
        }
        let path = dir.join(format!("rec-{}.idx", list.len()));
        std::fs::write(&path, build_stream_file_from(list, vec![fixed_list_subpacket(list, 24, &recs)], &[3])).unwrap();
        let f = open_ifile(path.to_str().unwrap()).unwrap();
        assert!(ifile_bracket_slice_with_tail(f, Some(1), Some(3), Some(2), &[]).is_err(), "{list}: stepped records");
        assert!(ifile_walk(f, ".[:].k", &[arg(Some(0)), arg(Some(3)), arg(None)]).is_err(), "{list}: field of records");
        let ok = ifile_walk(f, ".[:].k", &[arg(Some(0)), arg(Some(1)), arg(None)]).unwrap();
        shm::shfree(ok).unwrap();
        close_handle(f).unwrap();
    }
}
