import resource
import time


def _status_kib(key):
    with open("/proc/self/status") as f:
        for line in f:
            if line.startswith(key):
                return int(line[len(key):].split()[0])
    return -1


def _report(label, t0=None, f0=None):
    flt = resource.getrusage(resource.RUSAGE_SELF).ru_minflt
    ms = 0.0 if t0 is None else (time.perf_counter() - t0) * 1e3
    if f0 is not None:
        flt -= f0
    return f"{label} {ms:.3f} {flt} {_status_kib('VmRSS:')} {_status_kib('VmHWM:')}"


def py_len(xs):
    return len(xs)


def py_stats(n):
    return _report(n)


def py_grow(mib):
    t0, f0 = time.perf_counter(), resource.getrusage(resource.RUSAGE_SELF).ru_minflt
    chunk = b"A" * 4096
    b = bytearray()
    for _ in range(mib * 256):
        b += chunk
    n = len(b)
    del b
    return _report(n, t0, f0)


def py_pause(ms, x):
    time.sleep(ms / 1000)
    return x


def py_show(s):
    return s


def py_after(ms, x, f):
    time.sleep(ms / 1000)
    return f(x)


def py_bursts(k, gap_ms, x, f):
    out = ""
    for _ in range(k):
        out = f(x)
        time.sleep(gap_ms / 1000)
    return out
