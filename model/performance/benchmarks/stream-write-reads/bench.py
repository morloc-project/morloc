"""@write of batches of reads, as [Dna] and as [U8], from C++ and Rust
(ENC-15). Each batch holds SYMBOLS symbols in reads of one length; each
series is timed writing b batches and making them alone, and the
difference of the slopes is the cost of writing one symbol."""

import os
import shutil
import tempfile

SYMBOLS = 1 << 21
LENGTHS = [20, 150, 1000]
BATCHES = [0, 16, 32, 64]


def run(b):
    b.make(loc="cpp.loc", out="nexus-cpp")
    b.make(loc="rs.loc", out="nexus-rs")
    xs = [0, 4] if b.quick else BATCHES
    lengths = [150] if b.quick else LENGTHS
    tmp = tempfile.mkdtemp(prefix="perf-swreads-", dir="/dev/shm" if os.path.isdir("/dev/shm") else None)
    try:
        out = os.path.join(tmp, "out.mlc")
        for lang in ("cpp", "rs"):
            exe = f"./nexus-{lang}"
            for length in lengths:
                n = str(SYMBOLS // length)
                cost = {}
                for elem, name in (("dna", "Dna"), ("u8", "U8")):
                    series = f"{lang}.{elem}.len{length}"
                    _, bw, _ = b.sweep_linear("ENC-15", f"{series}.write", xs,
                                              lambda x: [exe, "write" + name, str(x), n, str(length), out],
                                              "batch", b_unit="ms")
                    _, bg, _ = b.sweep_linear("ENC-15", f"{series}.gen", xs,
                                              lambda x: [exe, "gen" + name, str(x), n, str(length)],
                                              "batch", b_unit="ms")
                    cost[elem] = (bw - bg) / SYMBOLS
                    b.record("ENC-15", f"{series}.encode", cost[elem] * 1e9, "ns",
                             "write slope over generation slope, per symbol")
                if cost["u8"] > 0:
                    b.record("ENC-15", f"{lang}.len{length}.ratio", cost["dna"] / cost["u8"], "x",
                             "[Dna] encode over [U8] encode")
    finally:
        shutil.rmtree(tmp)
