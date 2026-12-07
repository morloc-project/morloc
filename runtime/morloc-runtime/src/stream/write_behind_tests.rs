use super::*;
use crate::test_support::{write_json_batch, TempDir};
use crate::compression::CompressionLevel;

/// Write `batches` of strings to a file OStream through `@write`, with a
/// `buf_bytes` write buffer and `depth` batches compressed behind the
/// writer, flushing after the batches listed in `flush_after`.
fn write_strs(
    path: &std::path::Path,
    batches: &[Vec<String>],
    level: u8,
    buf_bytes: usize,
    depth: usize,
    flush_after: &[usize],
) {
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(buf_bytes as u64);
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(depth as u64);
    let list = parse_schema("as").unwrap();
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    for (i, b) in batches.iter().enumerate() {
        let json = serde_json::to_string(b).unwrap();
        write_json_batch(h, &list, &json, CompressionLevel::from_u8(level).unwrap());
        if flush_after.contains(&i) {
            shared_flush_buffer(h).unwrap();
        }
    }
    close_handle(h).unwrap();
    drop(_buf);
    drop(_depth);
}

/// The bytes the slot's write buffer claims, and the size of the block.
fn claimed_and_capacity(h: i64) -> (usize, usize) {
    with_process_local_slot(h, |local, slot| {
        let w = local.elem_schema.width;
        let claimed = BufLayout::new(w, slot.write_buffer_index_cap.get() as usize).data_at(slot.write_buffer_data_used.get() as usize);
        let block = crate::shm::rel2abs(slot.write_buffer.get())?;
        Ok((claimed, unsafe { crate::shm::shm_block_size(block) }.unwrap()))
    })
    .unwrap()
}

#[test]
fn a_writer_fills_the_buffer_its_publisher_made_whatever_its_own_setting() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("foreign_buffer_size");
    let path = dir.join("s.idx");
    let list = parse_schema("as").unwrap();
    let small = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    drop(small);
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(1 << 20);
    let words: Vec<String> = (0..2000).map(|i| format!("word-number-{i:08}")).collect();
    let json = serde_json::to_string(&words).unwrap();
    write_json_batch(h, &list, &json, CompressionLevel::from_u8(0).unwrap());
    let (claimed, capacity) = claimed_and_capacity(h);
    close_handle(h).unwrap();
    drop(_buf);
    assert!(claimed <= capacity, "the writer claims {claimed} bytes of a {capacity}-byte buffer");
    assert_eq!(read_strs(&path), words);
}

// What a file kept, whatever its end state (SLOT-28), read through a
// repaired copy (SLOT-29).
fn read_strs(path: &std::path::Path) -> Vec<String> {
    let list = parse_schema("as").unwrap();
    let copy = path.with_extension("repaired");
    let repaired = morloc_runtime_types::packet::repair_stream(&std::fs::read(path).unwrap()).unwrap();
    std::fs::write(&copy, repaired.bytes).unwrap();
    let h = open_istream(copy.to_str().unwrap()).unwrap();
    let mut out = Vec::new();
    loop {
        let arr = next_subpacket(h).unwrap();
        let n = unsafe { (*(arr as *const shm_types_crate::Array)).size };
        if n == 0 {
            shm::shfree(arr).unwrap();
            break;
        }
        let json = crate::json::voidstar_to_json_string(arr, &list).unwrap();
        out.extend(serde_json::from_str::<Vec<String>>(&json).unwrap());
        shm::shfree(arr).unwrap();
    }
    close_handle(h).unwrap();
    out
}

/// The sub-packets of a closed stream file, each as its on-disk bytes.
fn subpackets(path: &std::path::Path) -> Vec<Vec<u8>> {
    let bytes = std::fs::read(path).unwrap();
    let p = path.to_str().unwrap();
    let (mp, sz) = mmap_file_readonly(p).unwrap();
    let parsed = parse_stream_file(p, mp, sz).unwrap();
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize); }
    parsed
        .subpacket_entries
        .iter()
        .map(|e| {
            let at = e.offset as usize;
            let hdr = PacketHeader::from_bytes(bytes[at..at + PKT_HEADER_SIZE].try_into().unwrap()).unwrap();
            let len = PKT_HEADER_SIZE + hdr.offset as usize + hdr.length as usize;
            bytes[at..at + len].to_vec()
        })
        .collect()
}

/// Strings of lengths 1..=13, so element data regions need padding to 8.
fn odd_batches(n_batches: usize, per_batch: usize, fill: char) -> Vec<Vec<String>> {
    (0..n_batches)
        .map(|b| {
            (0..per_batch)
                .map(|i| {
                    let k = b * per_batch + i;
                    let mut s = format!("{k}:");
                    while s.len() < 1 + (k % 13) + 2 {
                        s.push(fill);
                    }
                    s
                })
                .collect()
        })
        .collect()
}

// A sub-packet's bytes depend only on its elements. The write buffer
// is reused across flushes, so alignment padding left unwritten would
// carry bytes of the batch before it.
#[test]
fn subpacket_bytes_do_not_depend_on_earlier_batches() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("padding");
    let dirty = dir.join("dirty.idx");
    let clean = dir.join("clean.idx");
    let first = vec![(0..40).map(|i| "Z".repeat(9 + i % 7)).collect::<Vec<_>>()];
    let second = odd_batches(1, 40, 'a');
    let both: Vec<Vec<String>> = first.iter().chain(second.iter()).cloned().collect();
    write_strs(&dirty, &both, 0, 1 << 20, 0, &[0]);
    write_strs(&clean, &second, 0, 1 << 20, 0, &[]);
    let d = subpackets(&dirty);
    let c = subpackets(&clean);
    assert_eq!(d.len(), 2);
    assert_eq!(c.len(), 1);
    assert_eq!(d[1], c[0], "the second sub-packet carries bytes of the first");
}

// The queue's depth changes when a sub-packet is written, never what or
// where: the file is the one a synchronous writer makes.
#[test]
fn the_queue_depth_changes_when_sub_packets_are_written_never_what() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("same");
    let sync = dir.join("sync.idx");
    let behind = dir.join("behind.idx");
    let batches = odd_batches(60, 37, 'q');
    for depth in [1, 3, 7] {
        write_strs(&sync, &batches, 3, 4096, 1, &[17, 41]);
        write_strs(&behind, &batches, 3, 4096, depth, &[17, 41]);
        let s = subpackets(&sync);
        assert!(s.len() > 20, "the test must fill many buffers, got {}", s.len());
        assert_eq!(s, subpackets(&behind), "depth {depth}");
        let want: Vec<String> = batches.concat();
        assert_eq!(read_strs(&behind), want, "depth {depth}");
    }
}

// SLOT-12: no more batches are outstanding than the queue's depth.
#[test]
fn outstanding_batches_never_exceed_the_queue_depth() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("depth");
    let path = dir.join("depth.idx");
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(3);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let (_gen, idx) = unpack_handle(h);
    let q = slot_queue(slot_ref(idx).unwrap()).unwrap();
    let before = q.pushed();
    let mut most = 0;
    for b in odd_batches(40, 37, 's') {
        write_one(h, &b, 3);
        most = most.max(q.outstanding());
        assert!(q.outstanding() <= 3, "{} batches outstanding, depth is 3", q.outstanding());
    }
    assert!(q.pushed().wrapping_sub(before) > 10, "the test must queue many buffers");
    close_handle(h).unwrap();
    drop(_buf);
    drop(_depth);
    assert!(most >= 1);
    assert_eq!(read_strs(&path), odd_batches(40, 37, 's').concat());
}

// SLOT-1
#[test]
fn a_stale_handle_never_touches_the_slot_it_used_to_name() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stale_write");
    let path = dir.join("stale.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let (gen_claim, idx) = unpack_handle(h);
    let slot = slot_ref(idx).unwrap();
    let q = slot_queue(slot).unwrap();
    let stale = pack_handle((gen_claim + 1) & GENERATION_MASK, idx);
    let pushed = q.pushed();
    let count = slot.element_count.get();
    let list = parse_schema("as").unwrap();
    let v = crate::json::read_json_with_schema("[\"a\"]", &list).unwrap();
    assert!(write_subpacket(stale, CompressionLevel::from_u8(0).unwrap(), v).is_err());
    assert!(shared_flush_buffer(stale).is_err());
    assert!(close_handle(stale).is_err());
    shm::shfree(v).unwrap();
    assert_eq!(q.pushed(), pushed, "a stale handle queued something");
    assert_eq!(slot.element_count.get(), count, "a stale handle wrote an element");
    assert!(lock_for_write(slot, (gen_claim + 1) & GENERATION_MASK, "stale").is_err());
    close_handle(h).unwrap();
}

fn fork_writer(h: i64, batches: Vec<Vec<String>>) -> crate::test_support::Child {
    crate::test_support::fork_child(20, move || {
        for b in &batches {
            write_one(h, b, 0);
        }
        true
    })
}

// SLOT-13: a writer that leaves through _exit, with elements still
// buffered, loses none of them.
#[test]
fn a_forked_writer_that_exits_without_flushing_loses_nothing() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("child_exit");
    let path = dir.join("child.idx");
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let batches = odd_batches(9, 23, 'c');
    assert_eq!(fork_writer(h, batches.clone()).wait(), 0, "writer status");
    close_handle(h).unwrap();
    drop(_buf);
    assert_eq!(read_strs(&path), batches.concat());
}

// SLOT-11: writes from two processes interleave only between writes.
#[test]
fn writes_from_two_processes_keep_each_write_whole() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("two_writers");
    let path = dir.join("two.idx");
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let tagged = |tag: char| -> Vec<Vec<String>> {
        (0..30).map(|w| (0..17).map(|i| format!("{tag}{w}:{i}")).collect()).collect()
    };
    let a = fork_writer(h, tagged('a'));
    let b = fork_writer(h, tagged('b'));
    assert_eq!((a.wait(), b.wait()), (0, 0));
    close_handle(h).unwrap();
    drop(_buf);
    let got = read_strs(&path);
    assert_eq!(got.len(), 2 * 30 * 17);
    for chunk in got.chunks(17) {
        let write = chunk[0].split(':').next().unwrap();
        for (i, e) in chunk.iter().enumerate() {
            assert_eq!(e, &format!("{write}:{i}"), "a write was split: {chunk:?}");
        }
    }
    for tag in ['a', 'b'] {
        let order: Vec<&str> = got.iter().step_by(17).map(|e| e.split(':').next().unwrap()).filter(|w| w.starts_with(tag)).collect();
        let want: Vec<String> = (0..30).map(|w| format!("{tag}{w}")).collect();
        assert_eq!(order, want, "one process's writes out of order");
    }
}

// SLOT-14: a writer killed inside the slot lock fails the stream; what
// was queued before it is still written, and the footer says FAILED.
#[test]
fn a_writer_killed_inside_the_slot_lock_fails_the_stream() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("killed_inside");
    let path = dir.join("killed.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let first = vec!["kept".to_string()];
    write_one(h, &first, 0);
    shared_flush_buffer(h).unwrap();
    let (_gen, idx) = unpack_handle(h);
    crate::test_support::fork_child(60, || {
        std::mem::forget(SlotGuard::lock(slot_ref(idx).unwrap()));
        true
    })
    .wait();
    let closed = close_handle(h);
    assert!(closed.is_err(), "closing a stream a writer died inside succeeded");
    let (mp, sz) = mmap_file_readonly(path.to_str().unwrap()).unwrap();
    let footer = try_read_footer(mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
    let footer = footer.unwrap().expect("a final footer");
    assert_eq!(footer.footer_status, morloc_runtime_types::packet::FOOTER_STATUS_FAILED);
    assert_eq!(read_strs(&path), first);
}

// SLOT-39
#[test]
fn reclaiming_a_poisoned_slot_frees_none_of_its_blocks() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("poisoned_reclaim");
    let path = dir.join("poisoned.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    write_one(h, &["held".to_string()], 0);
    let slot = slot_ref(unpack_handle(h).1).unwrap();
    let blocks: Vec<AbsPtr> = [slot.file_path.get(), slot.schema_str.get(), slot.write_buffer.get()]
        .into_iter()
        .map(|r| shm::rel2abs(r).unwrap())
        .collect();
    let counts = || blocks.iter().map(|&b| unsafe { shm::reference_count(b) }).collect::<Vec<_>>();
    let before = counts();
    assert_eq!(before, vec![Some(1); 3]);
    {
        let _g = SlotGuard::lock_any(slot).unwrap();
        slot.poisoned.set(1);
    }
    let e = close_handle(h).expect_err("a poisoned stream closed cleanly");
    assert!(format!("{e:?}").contains("died"), "unexpected error: {e:?}");
    assert_eq!(counts(), before, "reclaiming a poisoned slot freed one of its blocks");
    blocks.into_iter().for_each(free_uncounted);
}

// SLOT-39
#[test]
fn a_writer_dying_between_queueing_and_replacing_its_buffer_releases_it_once() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("died_mid_swap");
    let path = dir.join("mid_swap.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let first = vec!["kept".to_string(), "also kept".to_string()];
    write_one(h, &first, 0);
    let slot = slot_ref(unpack_handle(h).1).unwrap();
    let block = shm::rel2abs(slot.write_buffer.get()).unwrap();
    unsafe { shm::shincref(block) }.unwrap();
    let st = crate::test_support::fork_child(60, || {
        EXIT_BEFORE_INSTALL.with(|f| f.set(true));
        let _ = shared_flush_buffer(h);
        false
    })
    .wait();
    assert_eq!(st, EXIT_BEFORE_INSTALL_STATUS, "the writer did not die between the push and the install");
    assert_eq!(slot.write_buffer.get(), shm::abs2rel(block).unwrap(), "the slot no longer names the queued buffer");
    let e = close_handle(h).expect_err("a stream a writer died inside closed cleanly");
    assert!(format!("{e:?}").contains("died"), "unexpected error: {e:?}");
    let spares = slot_queue(slot).unwrap().spares_held();
    assert_eq!(
        unsafe { shm::reference_count(block) },
        Some(1 + spares),
        "the queued buffer was not released exactly once",
    );
    assert_eq!(read_strs(&path), first);
    shm::shfree(block).unwrap();
}

// SLOT-15: once close returns the file is finished, so its path reopens
// at once; writes through the closed handle fail.
#[test]
fn a_closed_stream_refuses_writes_and_its_path_reopens_at_once() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("reopen");
    let path = dir.join("reopen.idx");
    let p = path.to_str().unwrap();
    let h = open_ostream_with_schema(p, &crate::test_support::root("as")).unwrap();
    write_one(h, &["x".to_string()], 0);
    close_handle(h).unwrap();
    let list = parse_schema("as").unwrap();
    let v = crate::json::read_json_with_schema("[\"late\"]", &list).unwrap();
    assert!(write_subpacket(h, CompressionLevel::from_u8(0).unwrap(), v).is_err());
    shm::shfree(v).unwrap();
    let began = std::time::Instant::now();
    let again = append_to_path(p, &crate::test_support::root("as")).unwrap();
    assert!(began.elapsed() < std::time::Duration::from_millis(500));
    write_one(again, &["y".to_string()], 0);
    close_handle(again).unwrap();
    assert_eq!(read_strs(&path), vec!["x".to_string(), "y".to_string()]);
}

// SLOT-15: a flush returns once its elements are in the file.
#[test]
fn a_flush_makes_its_elements_readable_from_the_open_file() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("flush_visible");
    let path = dir.join("flush.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let batch: Vec<String> = (0..5).map(|i| format!("f{i}")).collect();
    write_one(h, &batch, 3);
    shared_flush_buffer(h).unwrap();
    assert_eq!(read_strs(&path), batch);
    close_handle(h).unwrap();
}

static SINK: Mutex<Vec<(i64, Vec<u8>, Vec<usize>)>> = Mutex::new(Vec::new());

unsafe extern "C" fn recording_sink(handle: i64, iov: *const libc::iovec, iovcnt: usize, _err: *mut *mut libc::c_char) -> i32 {
    let mut bytes = Vec::new();
    let parts = std::slice::from_raw_parts(iov, iovcnt);
    for v in parts {
        bytes.extend_from_slice(std::slice::from_raw_parts(v.iov_base as *const u8, v.iov_len));
    }
    SINK.lock().unwrap().push((handle, bytes, parts.iter().map(|v| v.iov_len).collect()));
    crate::custody::SINK_WRITTEN
}

// SLOT-16: a stdout stream's batches and footer have reached the nexus
// when its close returns.
#[test]
fn a_stdout_stream_reaches_the_nexus_before_its_close_returns() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    let mine = || SINK.lock().unwrap().iter().filter(|(x, ..)| *x == h).count();
    let batch: Vec<String> = (0..400).map(|i| format!("{i}:{}", "s".repeat(20))).collect();
    write_one(h, &batch, 0);
    let after_write = mine();
    close_handle(h).unwrap();
    let after_close = mine();
    drop(_buf);
    assert!(after_close >= after_write + 1, "the close returned before its footer reached the nexus");
    assert!(after_close >= 3, "the batches that filled buffers did not reach the nexus");
    assert!(open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).map(close_handle).is_ok(), "the stdout claim was not released");
}

// SLOT-16: a sub-packet reaches the sink as its header block, payload
// and padding, unjoined, and the parts make the whole packet.
#[test]
fn a_stdout_sub_packet_reaches_the_sink_in_parts_that_make_the_packet() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let seen = SINK.lock().unwrap().len();
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    let batch: Vec<String> = (0..300).map(|i| format!("{i}:{}", "p".repeat(i % 37))).collect();
    write_one(h, &batch, 0);
    close_handle(h).unwrap();
    drop(_buf);
    let mine: Vec<(Vec<u8>, Vec<usize>)> =
        SINK.lock().unwrap()[seen..].iter().filter(|(x, ..)| *x == h).map(|(_, b, p)| (b.clone(), p.clone())).collect();
    let dir = TempDir::new("stdout_parts");
    let path = dir.join("same.idx");
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let f = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    write_one(f, &batch, 0);
    close_handle(f).unwrap();
    drop(_buf);
    let on_disk = subpackets(&path);
    let mut data = 0;
    let mut sent: Vec<Vec<u8>> = Vec::new();
    for (bytes, lens) in &mine {
        assert_eq!(lens.iter().sum::<usize>(), bytes.len());
        let header = morloc_runtime_types::packet::PacketHeader::from_bytes(bytes[..PKT_HEADER_SIZE].try_into().unwrap()).unwrap();
        let head_len = PKT_HEADER_SIZE + header.offset as usize;
        if header.is_data() {
            data += 1;
            assert_eq!(bytes.len(), head_len + header.length as usize, "the parts do not make one packet");
            assert_eq!(lens.len(), 3, "a data sub-packet was not passed as header, payload and padding");
            assert_eq!(lens[0], head_len);
            assert!(lens[2] < 8 && (lens[1] + lens[2]) % 8 == 0);
            assert!(bytes[head_len + lens[1]..].iter().all(|&b| b == 0), "padding is not zero");
            sent.push(bytes.clone());
        }
    }
    assert!(data >= 2, "the batch did not fill several sub-packets");
    assert!(sent == on_disk, "the stdout sub-packets differ from the same batch's sub-packets in a file");
}

// SLOT-16, SLOT-11

// SLOT-35
#[test]
fn a_forked_child_whose_put_raised_fails_its_parents_stdio_stream() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        fail_written(h, "a put raised");
        true
    }));
    let e = close_handle(h).expect_err("the stream outlived a child's failed put").to_string();
    assert!(e.contains("a put raised"), "{e}");
}

fn stdout_elements(h: i64, from: usize) -> Vec<String> {
    let list = parse_schema("as").unwrap();
    let elem = parse_schema("s").unwrap();
    let mut got = Vec::new();
    for (x, bytes, _) in SINK.lock().unwrap()[from..].iter() {
        let header = morloc_runtime_types::packet::PacketHeader::from_bytes(bytes[..PKT_HEADER_SIZE].try_into().unwrap()).unwrap();
        if *x != h || !header.is_data() {
            continue;
        }
        let arr = shared_materialize_subpacket_from_bytes(bytes, &elem, crate::origin::Origin::Program).unwrap();
        got.extend(serde_json::from_str::<Vec<String>>(&crate::json::voidstar_to_json_string(arr, &list).unwrap()).unwrap());
        shm::shfree(arr).unwrap();
    }
    got
}

// SLOT-16, SLOT-11
#[test]
fn a_forked_child_writes_its_parents_stdout_in_write_order() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let seen = SINK.lock().unwrap().len();
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    write_one(h, &["1".to_string()], 0);
    shared_flush_buffer(h).unwrap();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        write_one(h, &["5".to_string()], 0);
        true
    }));
    write_one(h, &["3".to_string()], 0);
    close_handle(h).unwrap();
    assert_eq!(stdout_elements(h, seen), vec!["1", "5", "3"]);
}

// SLOT-13
#[test]
fn a_forked_stdout_writer_that_exits_without_flushing_loses_nothing() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let seen = SINK.lock().unwrap().len();
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        write_one(h, &["5".to_string()], 0);
        true
    }));
    close_handle(h).unwrap();
    assert_eq!(stdout_elements(h, seen), vec!["5"]);
}

// STRM-8, tla:StdioBracket_child_closes.bug
#[test]
fn a_forked_child_cannot_close_its_parents_stdout() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let seen = SINK.lock().unwrap().len();
    let h = open_stdio(MLC_KIND_OSTREAM, STDIO_KIND_STDOUT, &crate::test_support::root("as")).unwrap();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| close_handle(h).is_err()));
    write_one(h, &["3".to_string()], 0);
    close_handle(h).unwrap();
    assert_eq!(stdout_elements(h, seen), vec!["3"]);
}
#[test]
fn threads_write_one_stdio_stream_at_once_and_keep_each_write_whole() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(4096);
    let list = parse_schema("as").unwrap();
    let elem = parse_schema("s").unwrap();
    for stdio in [STDIO_KIND_STDOUT, STDIO_KIND_STDERR] {
        let seen = SINK.lock().unwrap().len();
        let h = open_stdio(MLC_KIND_OSTREAM, stdio, &crate::test_support::root("as")).unwrap();
        let (inside, held) = (std::sync::Barrier::new(2), std::sync::Barrier::new(2));
        std::thread::scope(|s| {
            s.spawn(|| with_process_local_slot(h, |_, _| {
                inside.wait();
                held.wait();
                Ok(())
            }).unwrap());
            inside.wait();
            let lone = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| write_one(h, &batch(9, 0), 0)));
            held.wait();
            assert!(lone.is_ok(), "a write failed while another thread held the stream's local slot");
        });
        std::thread::scope(|s| {
            for t in 0..4 {
                s.spawn(move || for b in 0..25 { write_one(h, &batch(t, b), 0) });
            }
        });
        close_handle(h).unwrap();
        let mut got: Vec<String> = Vec::new();
        for (x, bytes, _) in SINK.lock().unwrap()[seen..].iter() {
            let header = morloc_runtime_types::packet::PacketHeader::from_bytes(bytes[..PKT_HEADER_SIZE].try_into().unwrap()).unwrap();
            if *x != h || !header.is_data() {
                continue;
            }
            let arr = shared_materialize_subpacket_from_bytes(bytes, &elem, crate::origin::Origin::Program).unwrap();
            got.extend(serde_json::from_str::<Vec<String>>(&crate::json::voidstar_to_json_string(arr, &list).unwrap()).unwrap());
            shm::shfree(arr).unwrap();
        }
        let mut want: Vec<String> = (0..4).flat_map(|t| (0..25).flat_map(move |b| batch(t, b))).chain(batch(9, 0)).collect();
        let mut sorted = got.clone();
        sorted.sort();
        want.sort();
        assert!(sorted == want, "stdio kind {stdio}: {} elements arrived, {} were written", got.len(), want.len());
        for w in got.chunks(40) {
            let mut p = w[0].split(':').map(|x| x.parse::<usize>().unwrap());
            assert!(w == batch(p.next().unwrap(), p.next().unwrap()), "stdio kind {stdio}: a write was split or interleaved");
        }
    }
    drop(_buf);
    fn batch(t: usize, b: usize) -> Vec<String> {
        (0..40).map(|i| format!("{t}:{b}:{i}:{}", "w".repeat(i % 29))).collect()
    }
}

// DAEMON-15
#[test]
fn a_served_path_may_not_name_the_servers_stdio() {
    for p in ["-", "-2", "/dev/stdin", "/dev/stdout", "/dev/stderr", "/dev/fd/0", "/proc/self/fd/1",
              "/proc/1234/fd/1", "/proc/1234/task/1235/fd/2", "/dev//stdout", "/dev/./stdout",
              "/proc/thread-self/fd/0"] {
        assert!(names_server_stdio(p), "{p}");
    }
    for p in ["/dev/null", "/tmp/x", "-x", "data/-", "/proc/1234/status", "/proc/self/fdinfo/1"] {
        assert!(!names_server_stdio(p), "{p}");
    }
    for p in ["/dev/fd/../fd/1", "/dev/../dev/fd/1"] {
        assert!(names_server_stdio(p), "{p}");
    }
    #[cfg(target_os = "linux")]
    for p in ["/tmp/../proc/self/fd/1", "/proc/self/task/../fd/1", "/proc/self/root/proc/self/fd/1"] {
        assert!(names_server_stdio(p), "{p}");
    }
    struct Gone(std::path::PathBuf);
    impl Drop for Gone {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let dir = Gone(std::env::temp_dir().join(format!("morloc-d15-{}", std::process::id())));
    let _ = std::fs::remove_dir_all(&dir.0);
    std::fs::create_dir_all(&dir.0).unwrap();
    let link = |name: &str, to: &str| {
        let p = dir.0.join(name);
        std::os::unix::fs::symlink(to, &p).unwrap();
        p
    };
    let named = |p: &std::path::Path| names_server_stdio(p.to_str().unwrap());
    assert!(named(&link("out", "/dev/stdout")), "a link to /dev/stdout");
    assert!(named(&link("chain", "out")), "a relative link to a link to /dev/stdout");
    let to_root = "../".repeat(std::fs::canonicalize(&dir.0).unwrap().components().count() - 1);
    assert!(named(&link("up", &format!("{to_root}dev/fd/1"))), "a relative link through ..");
    assert!(named(&link("fds", "/dev/fd").join("1")), "a path through a linked directory");
    #[cfg(target_os = "linux")]
    {
        assert!(named(&link("up-proc", &format!("{to_root}proc/self/fd/1"))), "a relative link into /proc");
        assert!(named(&link("fds-proc", "/proc/self/fd").join("1")), "a path through a linked /proc directory");
    }
    assert!(!named(&link("plain", "/tmp")), "a link to an ordinary directory");
    assert!(!named(&dir.0.join("new-file")), "a file that does not exist yet");
}

// DAEMON-15
#[test]
fn a_served_call_cannot_open_stdout_and_leaves_no_claim() {
    let _shm = crate::own_test_registry();
    crate::custody::set_stdio_sink(recording_sink);
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let open = |kind| open_stdio_in(MLC_KIND_OSTREAM, kind, &crate::test_support::root("as"), StdoutMode::Refused);
        let first = open(STDIO_KIND_STDOUT).err();
        let second = open(STDIO_KIND_STDOUT).err();
        let stderr = open(STDIO_KIND_STDERR).map(close_handle);
        let refused = |e: &Option<MorlocError>| e.as_ref().is_some_and(|e| e.to_string().contains("not available"));
        let ok = refused(&first)
            && refused(&second)
            && matches!(stderr, Ok(Ok(())));
        if !ok {
            eprintln!("first {first:?}, second {second:?}, stderr {stderr:?}");
        }
        ok
    }));
}

// SLOT-13, DAEMON-1: stopping a writer finishes its file with the given
// status from what reached the queue.
#[test]
fn a_stopped_writer_finishes_its_file_with_the_given_status() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stopped");
    let path = dir.join("stopped.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let first = vec!["queued".to_string()];
    write_one(h, &first, 0);
    shared_flush_buffer(h).unwrap();
    write_one(h, &["buffered".to_string()], 0);
    let (gen, idx) = unpack_handle(h);
    crate::custody::host_stop(idx, morloc_runtime_types::packet::FOOTER_STATUS_FAILED);
    release_closed_slot(idx, gen);
    let (mp, sz) = mmap_file_readonly(path.to_str().unwrap()).unwrap();
    let footer = try_read_footer(mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
    assert_eq!(footer.unwrap().expect("a final footer").footer_status, morloc_runtime_types::packet::FOOTER_STATUS_FAILED);
    assert_eq!(read_strs(&path), first);
}

// SLOT-19, SLOT-22: a stop ends a writer's wait for its living closer to
// free the slot at once, and leaves the slot to that closer.
#[test]
fn stopping_a_writer_that_waits_for_its_closer_returns_at_once() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stop_awaiting_release");
    let mut fastest = std::time::Duration::MAX;
    for i in 0..5 {
        let path = dir.join(format!("{i}.idx"));
        let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
        let (gen, idx) = unpack_handle(h);
        let slot = slot_ref(idx).unwrap();
        let (q, seq) = {
            let guard = SlotGuard::lock_any(slot).unwrap();
            let p = guard.custody().unwrap();
            (p.queue(), p.push_close(0, crate::custody::Closing::Wait).unwrap())
        };
        q.wait_done(seq, q.epoch()).unwrap();
        std::thread::sleep(std::time::Duration::from_millis(2));
        let began = std::time::Instant::now();
        crate::custody::host_stop(idx, crate::custody::STATUS_DISCARD as u8);
        fastest = fastest.min(began.elapsed());
        assert!(slot_generation_is(slot, gen), "the writer freed a slot its living closer holds");
        release_closed_slot(idx, gen);
    }
    assert!(fastest < std::time::Duration::from_millis(10), "the fastest stop took {fastest:?}");
}

// SLOT-22: a stop sent while an idle writer is between its stop check and
// its sleep ends that sleep at once.
#[test]
fn a_stop_between_an_idle_writers_check_and_its_sleep_ends_it_at_once() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stop_before_sleep");
    let pause = std::time::Duration::from_millis(30);
    let mut late = Vec::new();
    for i in 0..5 {
        let path = dir.join(format!("{i}.idx"));
        let (tx, rx) = std::sync::mpsc::channel();
        let _pause = crate::test_support::arm(&crate::custody::PAUSE_BEFORE_SLEEP, (pause, tx));
        let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
        let (gen, idx) = unpack_handle(h);
        rx.recv_timeout(std::time::Duration::from_secs(5)).expect("the writer never went to sleep");
        let began = std::time::Instant::now();
        crate::custody::host_stop(idx, crate::custody::STATUS_DISCARD as u8);
        let ended = std::time::Instant::now();
        release_closed_slot(idx, gen);
        let resumed = rx.recv_timeout(std::time::Duration::from_secs(5)).expect("the writer's pause never ended");
        if began < resumed {
            late.push(ended.saturating_duration_since(resumed));
        }
    }
    assert!(!late.is_empty(), "no stop reached a writer inside its pause");
    let worst = late.iter().max().unwrap();
    assert!(*worst < std::time::Duration::from_millis(10), "a stop took {worst:?} past the pause: {late:?}");
}

// SLOT-19: a stop that reaches a writer after its closer died leaves the
// slot freed.
#[test]
fn a_stop_after_the_closer_died_frees_the_slot() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("stop_after_closer_died");
    for i in 0..100 {
        let path = dir.join(format!("{i}.idx"));
        let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
        let (gen, idx) = unpack_handle(h);
        let slot = slot_ref(idx).unwrap();
        let (q, seq) = {
            let guard = SlotGuard::lock_any(slot).unwrap();
            let p = guard.custody().unwrap();
            (p.queue(), p.push_close(0, crate::custody::Closing::Wait).unwrap())
        };
        q.wait_done(seq, q.epoch()).unwrap();
        q.set_test_closer(std::process::id(), 1);
        crate::custody::host_stop(idx, crate::custody::STATUS_DISCARD as u8);
        let freed = !slot_generation_is(slot, gen);
        if !freed {
            release_closed_slot(idx, gen);
        }
        assert!(freed, "stream {i}: the writer left the slot of a dead closer");
    }
}

// SLOT-32
#[test]
fn streams_share_the_queue_bytes_and_keep_no_more_spares_than_their_depth() {
    let _shm = crate::own_test_registry();
    const BLOCK: usize = 64 * 1024;
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(BLOCK as u64);
    let _queue = crate::test_support::QUEUE_BYTES.set(4 * BLOCK as u64);
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(4);
    let dir = TempDir::new("queue_bytes");
    let depth_of = |h: i64| slot_queue(slot_ref(unpack_handle(h).1).unwrap()).unwrap().depth();
    let hs: Vec<i64> = (0..8)
        .map(|i| open_ostream_with_schema(dir.join(format!("{i}.idx")).to_str().unwrap(), &crate::test_support::root("ai4")).unwrap())
        .collect();
    assert!(hs.iter().all(|&h| depth_of(h) == 1), "eight streams sharing four batches each hold more than one");
    let schema = parse_schema("ai4").unwrap();
    let batch = format!("[{}]", (0..20_000).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    for _ in 0..6 {
        write_json_batch(hs[0], &schema, &batch, CompressionLevel::from_u8(3).unwrap());
    }
    let q0 = slot_queue(slot_ref(unpack_handle(hs[0]).1).unwrap()).unwrap();
    assert!(q0.spares_held() <= 1, "{} spares behind a stream of depth 1", q0.spares_held());
    for &h in &hs[2..] {
        close_handle(h).unwrap();
    }
    let began = std::time::Instant::now();
    while depth_of(hs[0]) != 2 && began.elapsed() < std::time::Duration::from_secs(10) {
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    assert_eq!(depth_of(hs[0]), 2, "the two streams left did not take the others' share");
    for &h in &hs[..2] {
        close_handle(h).unwrap();
    }
}

// SLOT-32
#[test]
fn many_compressed_streams_stay_within_the_queue_bytes() {
    let _shm = crate::own_test_registry();
    const BLOCK: usize = 1 << 20;
    const N: usize = 24;
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(BLOCK as u64);
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(4);
    let dir = TempDir::new("many_streams");
    let schema = parse_schema("ai4").unwrap();
    let batch = format!("[{}]", (0..(BLOCK / 4)).map(|i| (i * 7919 % 100_003).to_string()).collect::<Vec<_>>().join(","));
    let peak_with = |limit: usize| {
        let _queue = crate::test_support::QUEUE_BYTES.set(limit as u64);
        let mut hist = [0usize; 64];
        let base = crate::shm::live_block_stats(&mut hist).1;
        let hs: Vec<i64> = (0..N)
            .map(|i| open_ostream_with_schema(dir.join(format!("{limit}-{i}.idx")).to_str().unwrap(), &crate::test_support::root("ai4")).unwrap())
            .collect();
        let mut peak = 0;
        for _ in 0..6 {
            for &h in &hs {
                write_json_batch(h, &schema, &batch, CompressionLevel::from_u8(3).unwrap());
                peak = peak.max(crate::shm::live_block_stats(&mut hist).1.saturating_sub(base));
            }
        }
        for h in hs {
            close_handle(h).unwrap();
        }
        peak
    };
    let limit = 4 * BLOCK;
    let bounded = peak_with(limit);
    let unbounded = peak_with(usize::MAX / 2);
    eprintln!("{N} streams of {BLOCK}-byte batches: peak {bounded} bytes held, {unbounded} without the bound");
    let allowed = limit.max(N * BLOCK) + 2 * N * BLOCK;
    assert!(bounded <= allowed, "{bounded} bytes held, more than {allowed}");
}

// SLOT-20
#[test]
fn where_a_batch_is_cut_does_not_depend_on_the_buffer_block() {
    let _shm = crate::own_test_registry();
    const LIMIT: usize = 1 << 20;
    let _limit = crate::test_support::WRITE_BUFFER_BYTES.set(LIMIT as u64);
    let dir = TempDir::new("cut_by_block");
    let schema = parse_schema("aj").unwrap();
    let ints = (0..100).map(|i| i.to_string()).collect::<Vec<_>>().join(",");
    let first = format!("[{ints}]");
    let then = format!("[{ints},{}]", vec!["1180591620717411303424"; 60000].join(","));
    let sizes_of = |name: &str, full_block: bool| {
        let path = dir.join(name);
        let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("aj")).unwrap();
        if full_block {
            let slot = slot_ref(unpack_handle(h).1).unwrap();
            let guard = SlotGuard::lock(slot).unwrap();
            let old = crate::shm::rel2abs(slot.write_buffer.get()).unwrap();
            let fresh = crate::shm::shmalloc(LIMIT).unwrap();
            guard.set_block(Block::WriteBuffer, slot_owns(crate::shm::abs2rel(fresh).unwrap()));
            free_uncounted(old);
        }
        for json in [&first, &then] {
            write_json_batch(h, &schema, json, CompressionLevel::from_u8(0).unwrap());
        }
        close_handle(h).unwrap();
        let r = open_istream(path.to_str().unwrap()).unwrap();
        let mut sizes = Vec::new();
        while let Some(frame) = shared_next_frame(r).unwrap() {
            sizes.push(unsafe { (*(frame as *const shm_types_crate::Array)).size });
            shm::shfree(frame).unwrap();
        }
        let _ = close_handle(r);
        sizes
    };
    let small = sizes_of("small.idx", false);
    let full = sizes_of("full.idx", true);
    assert!(small.len() > 1, "the elements fit in one sub-packet: {small:?}");
    assert_eq!(full, small, "the cuts depend on the block the buffer holds");
}

// SLOT-20: a write buffer starts small and grows as elements arrive,
// while sub-packets are still cut at the stream's configured size.
#[test]
fn a_write_buffer_starts_small_and_sub_packets_keep_their_size() {
    let _shm = crate::own_test_registry();
    const LIMIT: usize = 1 << 20;
    let _buf = crate::test_support::WRITE_BUFFER_BYTES.set(LIMIT as u64);
    let dir = TempDir::new("growing");
    let path = dir.join("grow.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("ai4")).unwrap();
    let (_, idx) = unpack_handle(h);
    let slot = slot_ref(idx).unwrap();
    let first = unsafe { crate::shm::shm_block_size(crate::shm::rel2abs(slot.write_buffer.get()).unwrap()) }.unwrap();
    let n = 300_000i64;
    let json = format!("[{}]", (0..n).map(|i| i.to_string()).collect::<Vec<_>>().join(","));
    let v = crate::json::read_json_with_schema(&json, &parse_schema("ai4").unwrap()).unwrap();
    write_subpacket(h, CompressionLevel::from_u8(0).unwrap(), v).unwrap();
    shm::shfree(v).unwrap();
    let block = unsafe { crate::shm::shm_block_size(crate::shm::rel2abs(slot.write_buffer.get()).unwrap()) }.unwrap();
    let records_end = record_at(4, slot.write_buffer_index_count.get() as usize);
    close_handle(h).unwrap();
    drop(_buf);
    assert!(records_end <= block, "the records ({records_end} bytes) run past their {block}-byte block");
    let r = open_istream(path.to_str().unwrap()).unwrap();
    let mut sizes = Vec::new();
    while let Some(frame) = shared_next_frame(r).unwrap() {
        sizes.push(unsafe { (*(frame as *const shm_types_crate::Array)).size });
        shm::shfree(frame).unwrap();
    }
    let _ = close_handle(r);
    assert!(first < LIMIT, "the first buffer took the whole {LIMIT} bytes");
    assert_eq!(sizes.iter().sum::<usize>(), n as usize);
    assert_eq!(sizes[0], full_index_cap(LIMIT, 4) as usize, "the first sub-packet was not cut at the configured size");
}

// FORK-2: a child's shutdown leaves the writer threads its parent runs.
#[test]
fn a_forked_child_can_shut_down_without_its_parents_writers() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("fork_teardown");
    let path = dir.join("hosted.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let ok = crate::test_support::exits_cleanly_in_a_forked_child(|| {
        registry_teardown();
        true
    });
    assert!(ok, "a child shutting down with its parent's writer did not exit cleanly");
    close_handle(h).unwrap();
}

// SLOT-19: the end-of-call sweep closes the call's open streams without
// waiting, and their writer frees each slot once its footer is written.
#[test]
fn a_call_sweep_pauses_the_calls_streams_and_their_writer_frees_the_slots() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("call_sweep");
    let path = dir.join("swept.idx");
    let prev = set_current_call_id(4242);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as"));
    set_current_call_id(prev);
    let h = h.unwrap();
    let first = vec!["kept".to_string()];
    write_one(h, &first, 0);
    let (gen, idx) = unpack_handle(h);
    sweep_call(4242);
    let began = std::time::Instant::now();
    while slot_generation_is(slot_ref(idx).unwrap(), gen) && began.elapsed() < std::time::Duration::from_secs(5) {
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    assert!(!slot_generation_is(slot_ref(idx).unwrap(), gen), "the swept stream's slot was never freed");
    let (mp, sz) = mmap_file_readonly(path.to_str().unwrap()).unwrap();
    let footer = try_read_footer(mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
    assert_eq!(footer.unwrap().expect("a final footer").footer_status, morloc_runtime_types::packet::FOOTER_STATUS_PAUSED);
    assert_eq!(read_strs(&path), first);
}

// A close after the writer stopped returns at once and frees the slot.
#[test]
fn a_close_after_its_writer_stopped_does_not_wait() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("after_stop");
    let path = dir.join("after_stop.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let (gen, idx) = unpack_handle(h);
    crate::custody::host_stop(idx, crate::custody::STATUS_DISCARD as u8);
    let began = std::time::Instant::now();
    let _ = close_handle(h);
    assert!(began.elapsed() < std::time::Duration::from_secs(2), "a close waited on a stopped writer");
    assert!(!slot_generation_is(slot_ref(idx).unwrap(), gen), "the slot was not released");
}

// A slot released without a close ends its writer, which then leaves
// the queue alone.
#[test]
fn a_writer_whose_slot_was_released_stops_reading_its_queue() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("released_under");
    let path = dir.join("released.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let (gen, idx) = unpack_handle(h);
    let slot = slot_ref(idx).unwrap();
    let q = slot_queue(slot).unwrap();
    release_closed_slot(idx, gen);
    let began = std::time::Instant::now();
    while q.has_consumer() && began.elapsed() < std::time::Duration::from_secs(5) {
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    assert!(!q.has_consumer(), "the writer kept reading a released slot's queue");
}

// A discarded stream writes what was queued, drops what was buffered,
// and keeps the temporary footer: the "writer did not finish" signal.
#[test]
fn a_discarded_stream_keeps_what_was_queued_and_no_final_footer() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("discard");
    let path = dir.join("discard.idx");
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let first = vec!["queued".to_string()];
    write_one(h, &first, 0);
    shared_flush_buffer(h).unwrap();
    write_one(h, &["buffered".to_string()], 0);
    shared_discard_handle(h).unwrap();
    let (mp, sz) = mmap_file_readonly(path.to_str().unwrap()).unwrap();
    let footer = try_read_footer(mp, sz);
    unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize) };
    assert!(footer.unwrap().is_none_or(|f| !f.final_footer), "a discarded stream has a final footer");
    assert_eq!(read_strs(&path), first);
}

fn write_one(h: i64, batch: &[String], level: u8) {
    let json = serde_json::to_string(batch).unwrap();
    write_json_batch(h, &parse_schema("as").unwrap(), &json, CompressionLevel::from_u8(level).unwrap());
}

// A staged stream writes each batch as its own sub-packet. One too large
// for a single frame is compressed on the spot, and must still land
// after the batches compressing behind the writer.
#[test]
fn staged_batch_of_many_frames_follows_queued_batches() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("staged");
    let path = dir.join("staged.idx");
    let _depth = crate::test_support::WRITE_BEHIND_DEPTH.set(8);
    let h = open_ostream_with_schema(path.to_str().unwrap(), &crate::test_support::root("as")).unwrap();
    let (_gen, idx) = unpack_handle(h);
    let slot = slot_ref(idx).unwrap();
    slot.staged.set(1);
    let small = odd_batches(4, 20, 'u');
    let big: Vec<String> = (0..1100).map(|i| format!("{i}:{}", "B".repeat(16 * 1024))).collect();
    let mut want = Vec::new();
    for b in &small[..3] {
        write_one(h, b, 3);
        want.extend(b.iter().cloned());
    }
    write_one(h, &big, 3);
    want.extend(big.iter().cloned());
    write_one(h, &small[3], 3);
    want.extend(small[3].iter().cloned());
    close_handle(h).unwrap();
    drop(_depth);
    assert_eq!(read_strs(&path), want);
}

// An element too large for the buffer is written on its own, between
// what came before and after it, with batches still compressing.
#[test]
fn oversize_element_keeps_its_place_behind_pending_batches() {
    let _shm = crate::own_test_registry();
    let dir = TempDir::new("oversize");
    let path = dir.join("oversize.idx");
    let mut batches = odd_batches(20, 37, 'r');
    batches.insert(12, vec!["big".to_string(), "x".repeat(20_000), "after".to_string()]);
    write_strs(&path, &batches, 3, 4096, 8, &[]);
    assert_eq!(read_strs(&path), batches.concat());
}
