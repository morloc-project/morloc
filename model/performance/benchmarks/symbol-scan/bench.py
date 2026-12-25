"""An alphabet check alone (ENC-16): the nibble-table scan against the
byte-at-a-time check and memcpy, for an ASCII alphabet (ACGT) and one with
symbols above 0x7F, in L1, in L2 and from DRAM, and over runs of short
reads. The binary times each case itself, best of many repetitions."""

import subprocess


def run(b):
    env_target = b.path("target")
    subprocess.run(["cargo", "build", "--release", "--quiet", "--target-dir", env_target],
                   cwd=b.dir, check=True)
    cmd = [b.path("target", "release", "symbol-scan")] + (["--quick"] if b.quick else [])
    out = subprocess.run(cmd, cwd=b.dir, check=True, capture_output=True, text=True).stdout
    ns = {}
    for line in out.splitlines():
        series, v = line.split("\t")
        ns[series] = float(v)
        b.record("ENC-16", series, ns[series], "ns", "per byte")
    for alphabet in ("ascii", "general"):
        for level in ("l1", "l2", "dram"):
            b.record("ENC-16", f"{alphabet}.{level}.ratio", ns[f"{alphabet}.{level}.scan"] / ns[f"{level}.memcpy"], "x",
                     "scan over memcpy of the same bytes")
