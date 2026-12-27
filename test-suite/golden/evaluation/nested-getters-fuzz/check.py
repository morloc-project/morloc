"""Print whether each function of gen.py's program returns what it should."""
import json
import subprocess
import sys

exe, expected = sys.argv[1], sys.argv[2]
bad = 0
for name, arg, want in json.load(open(expected)):
    run = subprocess.run([exe, name, arg], stdin=subprocess.DEVNULL, capture_output=True, text=True)
    if run.stdout.strip() != str(want):
        bad += 1
        print(f"BAD {name} {arg}: {run.stdout.strip()}, not {want}")
        print(run.stderr, file=sys.stderr)
print("values", "wrong" if bad else "ok")
