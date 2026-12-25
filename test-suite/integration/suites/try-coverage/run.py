#!/usr/bin/env python3
"""Run every case of cases.py as a command of its own:
run.py [LANG ...] [-j N] [-p REGEX]; -p keeps the cases whose name matches."""
import argparse
import os
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

import cases

CHUNKS = 6


def check(exe, name, wanted):
    wrong = []
    for arg, want in zip(("0", "3"), wanted):
        p = subprocess.run([exe, name, arg], capture_output=True, text=True)
        got = p.stdout.strip().strip('"') if p.returncode == 0 else "FAILS"
        if got != want:
            wrong.append(f"{name} {arg}: want {want}, got {got}")
    return wrong


def chunk(lang, k, jobs, only):
    chosen, text = cases.separate(lang, k, CHUNKS, only)
    if not chosen:
        return 0, []
    base = f"{lang}{k}"
    with open(base + ".loc", "w") as f:
        f.write(text)
    p = subprocess.run(["morloc", "make", "-o", base, base + ".loc"], capture_output=True, text=True)
    if p.returncode != 0:
        return len(chosen), [f"{base} does not build: {(p.stderr + p.stdout)[:2000]}"]
    with ThreadPoolExecutor(jobs) as pool:
        results = pool.map(lambda c: check("./" + base, c[0], c[3:]), chosen)
        return len(chosen), [w for ws in results for w in ws]


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("langs", nargs="*", default=[])
    ap.add_argument("-j", type=int, default=4)
    ap.add_argument("-p", default="")
    args = ap.parse_args()
    os.environ.setdefault("MORLOC_LANG_PARAMS", "rust:lto=off")
    failed = 0
    with tempfile.TemporaryDirectory(prefix="try-coverage-") as tmp:
        os.chdir(tmp)
        for lang in args.langs or list(cases.LANGS):
            total, wrong = 0, []
            for k in range(CHUNKS):
                n, ws = chunk(lang, k, args.j, args.p)
                total, wrong = total + n, wrong + ws
            print(f"{lang}: {total} cases, {len(wrong)} wrong", flush=True)
            for w in wrong:
                print("  " + w)
            failed += len(wrong)
        os.chdir("/")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
