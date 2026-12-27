"""Run every case in the nexus and in each language's pool, and compare.

Where no nexus command is named, the others match Python: the nexus does not
evaluate `**`, and a NUL cannot be passed as a bare argument."""
import concurrent.futures
import itertools
import json
import subprocess

BIG = 2**62
ENDS = [0, 1, 4, 9, -1, -4, -9]
XS = [10, 20, 30, 40]
CASES = {
    ("ats", "at"): [XS, [0, 3, 4, -1, -4, -5, 3 * 10**9, -3 * 10**9, BIG, -BIG]],
    ("cuts", "cut"): [XS, [list(k) for k in itertools.product(ENDS, ENDS, [1, 2, -1, -3, BIG, -BIG])]],
    ("pows", None): [[[3, 4], [0, 0], [-2, 3], [-1, 63], [2, 0], [2, -1], [1, -1], [0, -1]]],
    ("reads", "readInts"): [["[1,2]", "[]", "[1,2", "[1,\"a\"]", "", "null", "[1] 2", "{}"]],
    ("braces", None): [["a\0b", "\0"]],
    ("braces", "brace"): [["a", "", "{}", "'\"", "{s}", "\\n", "%d"]],
}


def run(where, name, args):
    argv = ["./" + where, name] + [a if isinstance(a, str) else json.dumps(a) for a in args]
    r = subprocess.run(argv, capture_output=True, text=True)
    return json.loads(r.stdout) if r.returncode == 0 else "refused: " + r.stderr.strip()[-200:]


with concurrent.futures.ThreadPoolExecutor(6) as pool:
    WANT = {
        k: list(pool.map(lambda x: run("nexus", k[1], args[:-1] + [x]), args[-1]))
        for k, args in CASES.items() if k[1]
    }

for (name, one), args in CASES.items():
    want = WANT[name, one] if one else run("pool-py", name, args)
    if name != "cuts":
        print(name, json.dumps(want))
    else:
        model = [json.dumps(XS[a:b:s], separators=(",", ":")) for a, b, s in args[1]]
        print(name, len(want), "cases,", sum(w == m for w, m in zip(want, model)), "as Python slices")
    for lang in ("py", "cpp", "rust", "r"):
        got = run("pool-" + lang, name, args)
        if got == want:
            print(" ", lang, "agrees")
        elif isinstance(got, str):
            print(" ", lang, got)
        else:
            bad = [(k, w, g) for k, w, g in zip(args[-1], want, got) if w != g]
            print(" ", lang, "differs in", len(bad), "cases:", bad[:3])
