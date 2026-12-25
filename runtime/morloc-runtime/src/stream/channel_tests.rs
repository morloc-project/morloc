use super::*;
use crate::json::{read_json_with_schema, voidstar_to_json_string};

fn batch(json: &str) -> AbsPtr {
    read_json_with_schema(json, &parse_schema("as").unwrap()).unwrap()
}

fn write(h: i64, json: &str) -> Result<(), MorlocError> {
    let v = batch(json);
    let r = write_subpacket(h, crate::compression::CompressionLevel::NONE, v)
        .and_then(|()| shared_flush_buffer(h));
    crate::shm::shfree(v).unwrap();
    r
}

fn read(h: i64) -> Result<Option<String>, MorlocError> {
    match shared_next_frame(h)? {
        None => Ok(None),
        Some(p) => {
            let s = voidstar_to_json_string(p, &parse_schema("as").unwrap()).unwrap();
            crate::shm::shfree(p).unwrap();
            Ok(Some(s))
        }
    }
}

// SLOT-35
#[test]
fn a_sink_put_that_raised_fails_its_channel_after_what_was_handed_on() {
    let _shm = crate::own_test_registry();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
        write(h, r#"["a"]"#).unwrap();
        fail_written(h, "a put raised");
        let refused = write(h, r#"["b"]"#).is_err();
        let first = read(h).unwrap();
        let failed = read(h).err().is_some_and(|e| e.to_string().contains("a put raised"));
        let _ = close_handle(h);
        let _ = shared_settle_channel(h);
        refused && first.as_deref() == Some(r#"["a"]"#) && failed
    }));
}

#[test]
fn a_settled_channel_leaves_no_reference_counted_to_its_process() {
    let _shm = crate::own_test_registry();
    assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
        let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
        write(h, r#"["a"]"#).unwrap();
        write(h, r#"["b"]"#).unwrap();
        close_handle(h).unwrap();
        let _ = read(h).unwrap();
        shared_settle_channel(h).unwrap();
        let held = crate::shm::held_references();
        if held != 0 {
            eprintln!("a settled channel left {held} references counted");
        }
        held == 0
    }));
}

#[test]
fn a_channel_delivers_batches_in_order_then_ends() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    write(h, r#"["a","bc"]"#).unwrap();
    write(h, r#"["","d"]"#).unwrap();
    close_handle(h).unwrap();
    assert_eq!(read(h).unwrap().as_deref(), Some(r#"["a","bc"]"#));
    assert_eq!(read(h).unwrap().as_deref(), Some(r#"["","d"]"#));
    assert_eq!(read(h).unwrap(), None);
    shared_settle_channel(h).unwrap();
}

#[test]
fn a_failure_follows_the_queued_batches_and_settles_as_an_error_once_read() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    write(h, r#"["x"]"#).unwrap();
    shared_channel_fail(h, "\u{1}0\u{1f}bad line 7\u{2}").unwrap();
    assert_eq!(read(h).unwrap().as_deref(), Some(r#"["x"]"#));
    let e = read(h).unwrap_err().to_string();
    assert!(e.contains("\u{1}0\u{1f}bad line 7\u{2}"), "{e}");
    let e = shared_settle_channel(h).unwrap_err().to_string();
    assert!(e.contains("bad line 7"), "{e}");
}

/// The reader's own request then replies with the producer's status.
#[test]
fn a_producers_failed_conversion_is_noted_by_its_reader() {
    use std::io::Write;
    use std::os::fd::AsRawFd;
    let _shm = crate::own_test_registry();
    let (ours, theirs) = std::os::unix::net::UnixStream::pair().unwrap();
    (&theirs).write_all(&crate::packet::PacketHeader::ping().to_bytes()).unwrap();
    let request = unsafe { crate::ipc_ffi::read_request(ours.as_raw_fd()) }.ok().unwrap();
    unsafe { libc::free(request.cast()) };
    for (unconverted, noted) in [(false, None), (true, Some(b"too big".to_vec()))] {
        let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
        if unconverted {
            shared_channel_unconverted(h, "too big").unwrap();
        } else {
            shared_channel_fail(h, "too big").unwrap();
        }
        assert!(read(h).is_err());
        assert_eq!(crate::ipc_ffi::take_conversion_failure(), noted);
        let _ = shared_settle_channel(h);
        crate::ipc_ffi::take_conversion_failure();
    }
}

#[test]
fn a_failure_nobody_read_is_not_an_error() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    write(h, r#"["x"]"#).unwrap();
    shared_channel_fail(h, "bad line 9").unwrap();
    assert_eq!(read(h).unwrap().as_deref(), Some(r#"["x"]"#));
    shared_settle_channel(h).unwrap();
}

#[test]
fn settling_early_stops_the_producer_at_its_next_write() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    write(h, r#"["x"]"#).unwrap();
    shared_settle_channel(h).unwrap();
    assert!(write(h, r#"["y"]"#).is_err());
    // Settling again, or the producer's call ending, is harmless.
    shared_settle_channel(h).unwrap();
    shared_channel_ended(h).unwrap();
}

// SLOT-21: a waiting reader wakes when a batch is queued, not at its
// next look.
#[test]
fn a_waiting_reader_wakes_when_a_batch_arrives() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    let sent = std::sync::Arc::new(std::sync::Mutex::new(None::<std::time::Instant>));
    let s2 = sent.clone();
    let producer = std::thread::spawn(move || {
        std::thread::sleep(std::time::Duration::from_millis(150));
        *s2.lock().unwrap() = Some(std::time::Instant::now());
        write(h, r#"["x"]"#).unwrap();
        close_handle(h).unwrap();
    });
    assert_eq!(read(h).unwrap().as_deref(), Some(r#"["x"]"#));
    let lag = sent.lock().unwrap().unwrap().elapsed();
    producer.join().unwrap();
    assert_eq!(read(h).unwrap(), None);
    shared_settle_channel(h).unwrap();
    assert!(lag < std::time::Duration::from_millis(50), "the reader saw the batch {lag:?} late");
}

#[test]
fn a_full_channel_holds_its_producer_until_a_reader_takes_a_batch() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    for _ in 0..channel_depth() {
        write(h, r#"["x"]"#).unwrap();
    }
    let produced = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let p2 = produced.clone();
    let producer = std::thread::spawn(move || {
        write(h, r#"["last"]"#).unwrap();
        p2.store(true, std::sync::atomic::Ordering::SeqCst);
        close_handle(h).unwrap();
    });
    std::thread::sleep(std::time::Duration::from_millis(50));
    assert!(!produced.load(std::sync::atomic::Ordering::SeqCst));
    let mut n = 0;
    while let Some(_) = read(h).unwrap() {
        n += 1;
    }
    producer.join().unwrap();
    assert_eq!(n, channel_depth() + 1);
    shared_settle_channel(h).unwrap();
}

#[test]
fn a_channel_has_no_path() {
    let _shm = crate::own_test_registry();
    let h = shared_open_channel(&crate::test_support::root("as")).unwrap();
    let e = crate::handle_scan::portable_path(h).unwrap_err().to_string();
    assert!(e.contains("cannot leave it"), "{e}");
    shared_settle_channel(h).unwrap();
}
