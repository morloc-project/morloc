"""HEAP-1..5: how a pool's heap policy serves the allocation patterns pools
meet. Each policy is an environment, timed interleaved with the others
(every repetition visits every policy and size once). The pool itself
reports what the harness cannot see from outside, since pools are not its
waited-for children: milliseconds and minor faults inside the timed work,
and its resident and peak memory when it returns.

  drain  a stream of 256 MiB of I64 pulled with @next, by batch size (KiB)
  churn  1 GiB of buffers of one size made, filled and dropped (KiB)
  grow   one buffer grown to n MiB, 4 KiB at a time
  peak   n MiB held then dropped; resident memory 1.5 s later (MiB)
  mixed  rounds of 64 buffers of 1 KiB to k KiB, sizes varying (KiB)
  burst  eight calls of 16 mixed rounds (k = 4 MiB), g ms apart; the last
         call's time and faults (ms)
"""

import os
import shutil

import perf

MIB = 1 << 20
TOTAL_ELEMS = 32 * MIB  # 256 MiB of I64 per drain
POLICIES = {
    "adaptive": {},
    "static": {"MORLOC_HEAP_TRIM_IDLE_MS": "0"},
    "glibc": {"MORLOC_MALLOC_TUNING": "off"},
}
LANGS = {"rs": "Rs", "cpp": "Cpp", "py": "Py"}
SIZES = {
    "drain": [256, 1024, 4096, 16384, 65536],
    "churn": [256, 1024, 4096, 16384, 65536],
    "grow": [8, 32, 128, 512],
    "peak": [64, 256, 1024],
    "mixed": [1024, 4096, 16384],
    "burst": [100, 500, 1500, 3000],
}
QUICK = {"drain": [1024, 16384], "churn": [1024, 16384], "grow": [32], "peak": [256], "mixed": [4096], "burst": [1500]}
WORKLOAD_LANGS = {
    "drain": ["rs", "cpp", "py"], "churn": ["rs", "cpp"], "grow": ["rs", "cpp", "py"], "peak": ["rs", "cpp"],
    "mixed": ["rs", "cpp"], "burst": ["rs", "cpp"],
}
ITEMS = {"drain": "HEAP-1", "churn": "HEAP-2", "grow": "HEAP-3", "peak": "HEAP-4", "mixed": "HEAP-5", "burst": "HEAP-6"}


def command(work, lang, x, stage):
    cmd = work + LANGS[lang]
    if work == "drain":
        return ["./nexus", cmd, os.path.join(stage, f"{x}.st")]
    if work == "churn":
        return ["./nexus", cmd, str(x), str(1024 * 1024 // x)]
    if work == "mixed":
        return ["./nexus", cmd, str(x), str(65536 // x)]
    return ["./nexus", cmd, str(x)]


def parse(out):
    """The pool's line: label, ms, minor faults, VmRSS KiB, VmHWM KiB."""
    f = out.decode().strip().strip('"').split()
    return {"pool_ms": float(f[1]), "pool_flt": int(f[2]), "pool_rss_kib": int(f[3]), "pool_hwm_kib": int(f[4])}


def run(b):
    b.make()
    stage = b.path("stage")
    os.makedirs(stage, exist_ok=True)
    sizes = QUICK if b.quick else SIZES
    for k in sizes["drain"]:
        elems = k * 1024 // 8
        perf.timed(["./nexus", "writeBatches", str(elems), str(TOTAL_ELEMS // elems), os.path.join(stage, f"{k}.st")], b.dir)
    try:
        for work, xs in sizes.items():
            for lang in WORKLOAD_LANGS[work]:
                sweep(b, work, lang, xs, stage)
    finally:
        shutil.rmtree(stage)


def sweep(b, work, lang, xs, stage):
    runs = {(p, x): [] for p in POLICIES for x in xs}
    for _ in range(b.reps):
        for x in xs:
            for p, env in POLICIES.items():
                wall, rss, out, cpu = perf.timed_cpu(command(work, lang, x, stage), b.dir, env=env)
                runs[p, x].append((wall, cpu, parse(out)))
    for x in xs:
        for p in POLICIES:
            rs = runs[p, x]
            best = min(rs, key=lambda r: r[0])
            pool = best[2] if work in ("peak", "drain", "burst") else min(rs, key=lambda r: r[2]["pool_ms"])[2]
            timing = perf.Timing([r[0] for r in rs], 0, b"", [r[1] for r in rs], {})
            b.point(f"{work}.{lang}.{p}", x, timing, **pool)
            series = f"{work}.{lang}.{p}.{x}"
            if work == "peak":
                b.record("HEAP-4", f"{series}.held", pool["pool_rss_kib"] / 1024, "MiB", "resident 1.5 s after the peak")
            else:
                item = ITEMS[work]
                ms = best[0] * 1e3 if work == "drain" else pool["pool_ms"]
                b.record(item, f"{series}.ms", ms, "ms", "wall" if work == "drain" else "inside the pool")
                b.record(item, f"{series}.flt", pool["pool_flt"], "faults", "minor faults")
                b.record(item, f"{series}.hwm", pool["pool_hwm_kib"] / 1024, "MiB", "pool peak resident")
