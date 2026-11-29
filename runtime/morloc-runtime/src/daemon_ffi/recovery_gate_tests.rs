use super::*;
use std::time::Duration;

static RECOVERY_FLAG: std::sync::Mutex<()> = std::sync::Mutex::new(());

// DAEMON-1: a nexus thread outside any request that reads shared memory
// (a stdio connection, a spawn watcher) holds off the unmap too.
#[test]
fn recovery_waits_for_a_thread_reading_shared_memory_and_admits_none() {
    let _flag = RECOVERY_FLAG.lock().unwrap_or_else(|e| e.into_inner());
    let (inside_tx, inside_rx) = std::sync::mpsc::channel();
    let (leave_tx, leave_rx) = std::sync::mpsc::channel::<()>();
    let reader = std::thread::spawn(move || {
        let guard = enter_shm_user().expect("admitted before recovery");
        inside_tx.send(()).unwrap();
        leave_rx.recv().unwrap();
        drop(guard);
    });
    inside_rx.recv().unwrap();
    assert!(begin_recovery());
    let admitted_during = enter_shm_user().is_some();
    let drained_while_reading = wait_for_requests(Duration::from_millis(200));
    leave_tx.send(()).unwrap();
    let drained_after = wait_for_requests(Duration::from_secs(5));
    reader.join().unwrap();
    end_recovery();
    let admitted_after = enter_shm_user().is_some();
    assert!(!admitted_during, "a reader was admitted during recovery");
    assert!(!drained_while_reading, "recovery saw no readers while one was reading");
    assert!(drained_after, "recovery never saw the reader finish");
    assert!(admitted_after, "readers were refused after recovery ended");
}

#[test]
fn recovery_waits_for_requests_already_running_and_admits_none() {
    let _flag = RECOVERY_FLAG.lock().unwrap_or_else(|e| e.into_inner());
    let (inside_tx, inside_rx) = std::sync::mpsc::channel();
    let (leave_tx, leave_rx) = std::sync::mpsc::channel::<()>();
    let request = std::thread::spawn(move || {
        let guard = enter_request().expect("admitted before recovery");
        inside_tx.send(()).unwrap();
        leave_rx.recv().unwrap();
        drop(guard);
    });
    inside_rx.recv().unwrap();
    assert!(begin_recovery());
    let admitted_during = enter_request().is_some();
    let drained_while_running = wait_for_requests(Duration::from_millis(200));
    leave_tx.send(()).unwrap();
    let drained_after = wait_for_requests(Duration::from_secs(5));
    request.join().unwrap();
    end_recovery();
    let admitted_after = enter_request().is_some();
    assert!(!admitted_during, "a request was admitted during recovery");
    assert!(!drained_while_running, "recovery saw no requests while one was running");
    assert!(drained_after, "recovery never saw the running request finish");
    assert!(admitted_after, "requests were refused after recovery ended");
}
