#!/usr/bin/env python3
"""Run each command of a `cases.py batch` program at 0 and 3; each prints an
empty string if every case it holds is right. commands.py EXE PROGRAM"""
import re
import subprocess
import sys

exe, program = sys.argv[1:]
with open(program) as f:
    names = re.match(r"module main \((.*)\)", f.readline()).group(1).split(", ")
wrong = []
for name in names:
    for arg in ("0", "3"):
        p = subprocess.run([exe, name, arg], capture_output=True, text=True)
        if p.returncode != 0 or p.stdout.strip() != '""':
            wrong.append(f"{name} {arg}: {p.stdout.strip()} {p.stderr.strip()}")
print(f"{2 * len(names)} runs, {len(wrong)} wrong")
print("".join(w + "\n" for w in wrong), end="")
