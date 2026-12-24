#!/usr/bin/env python3
"""Hold morloc values in the native types a table names, and print what comes back.

    native-types.py (cpp|rust) (field|form) TABLE

Each table line is `native | morloc | value ; value ...`, the values in JSON,
the first one a value the native type can hold. `field` maps a record whose
field `f` has the morloc type to a user's struct whose field has the native
one, and sends each value through every use of the field: crossing whole, got,
set and built. `form` gives a newtype of the morloc type the native type as its
form, and sends each value alone and in a list, an optional, a tuple and a
record, and has a sourced function tell the value it was given (`read`). One line is printed per value: what came back if every use agrees, else
each use's own result. A result is the value, `refused` (the program fails with
an error), `refused at build`, or `CRASH`.

A line starting with `!` is expected to be refused at build. It is built alone
and only crosses whole, so that nothing but the crossing can refuse it. The
rest are built as one program, and one by one if that fails.
Sources and build logs are left under ./cases.
"""
import json
import os
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

lang, position, table = sys.argv[1:]
ROOT = {"cpp": "root-cpp", "rust": "root-rust"}[lang]
ID = {"cpp": "idcpp", "rust": "idrust"}[lang]
TAG = {"cpp": "Cpp", "rust": "Rust"}[lang]

rows = []
for line in open(table):
    line = line.strip()
    if line and not line.startswith("--"):
        alone = line.startswith("!")
        native, general, values = [x.strip() for x in line.lstrip("!").split(" | ")]
        rows.append((len(rows), alone, native, general, [v.strip() for v in values.split(" ; ")]))


def field_source(k, native, general, alone):
    names = ["whole"] if alone else ["whole", "get", "set", "build"]
    loc = f"""
record H{k} where
  f :: {general}
  n :: Int
record {TAG} => H{k} = "H{k}"
source {TAG} from "h.{'hpp' if lang == 'cpp' else 'rs'}" ("n{k}")
n{k} :: H{k} -> Int
whole{k} :: H{k} -> H{k}
whole{k} h = {ID} h
""" + ("" if alone else f"""get{k} :: H{k} -> ({general}, Int)
get{k} h = {ID} (.f h, n{k} h)
set{k} :: H{k} -> {general} -> H{k}
set{k} h x = {ID} (.(.f = x) h)
build{k} :: {general} -> (H{k}, Int)
build{k} x = {ID} (h, n{k} h) where
  h = {{f = x, n = 3}}
""")
    if lang == "cpp":
        src = f"struct H{k} {{ {native} f; int64_t n; }};\ninline int64_t n{k}(const H{k}& h) {{ return h.n; }}\n"
    else:
        src = (f"#[derive(Clone)]\npub struct H{k} {{ pub f: {native}, pub n: i64 }}\n"
               f"pub fn n{k}(h: &H{k}) -> i64 {{ h.n }}\n")
    return names, loc, src


def form_source(k, native, general, alone):
    names = ["one", "read", "list", "opt", "tup", "rec"]
    loc = f"""
newtype N{k} = {general}
type {TAG} => N{k} = "{native}"
record R{k} where
  f :: N{k}
  n :: Int
source {TAG} from "h.{'hpp' if lang == 'cpp' else 'rs'}" ("tell{k}")
tell{k} :: N{k} -> Str
read{k} :: N{k} -> Str
read{k} x = tell{k} x
one{k} :: N{k} -> N{k}
one{k} x = {ID} x
list{k} :: [N{k}] -> [N{k}]
list{k} x = {ID} x
opt{k} :: ?N{k} -> ?N{k}
opt{k} x = {ID} x
tup{k} :: (N{k}, Int) -> (N{k}, Int)
tup{k} x = {ID} x
rec{k} :: R{k} -> R{k}
rec{k} x = {ID} x
"""
    if lang == "cpp":
        src = f"inline std::string tell{k}(const {native}& x) {{ return tell(x); }}\n"
    else:
        shown = {"bool": "x as u8", "f32": "x as f64"}.get(native, "x")
        src = f"pub fn tell{k}(x: {native}) -> String {{ format!(\"{{}}\", {shown}) }}\n"
    return names, loc, src


source = field_source if position == "field" else form_source
PRELUDE = {
    "cpp": "#pragma once\n#include <cstdint>\n#include <deque>\n#include <memory>\n#include <optional>\n"
           "#include <charconv>\n#include <string>\n#include <tuple>\n#include <vector>\n"
           "template <typename T> std::string tell(T x) {\n"
           "    char b[64];\n"
           "    if constexpr (std::is_floating_point_v<T>) {\n"
           "        return std::string(b, std::to_chars(b, b + 64, double(x)).ptr);\n"
           "    } else if constexpr (std::is_signed_v<T>) {\n"
           "        return std::to_string((long long)x);\n"
           "    } else {\n"
           "        return std::to_string((unsigned long long)x);\n"
           "    }\n"
           "}\n",
    "rust": "",
}[lang]


def build(name, picked):
    d = os.path.join("cases", name)
    os.makedirs(d)
    parts = [(k, *source(k, native, general, alone)) for k, alone, native, general, _ in picked]
    exports = ", ".join(n + str(k) for k, names, _, _ in parts for n in names)
    with open(os.path.join(d, "main.loc"), "w") as f:
        f.write(f"module main ({exports}, spare)\nimport {ROOT}\nspare :: Int\nspare = 0\n" + "".join(p[2] for p in parts))
    with open(os.path.join(d, "h.hpp" if lang == "cpp" else "h.rs"), "w") as f:
        f.write(PRELUDE + "".join(p[3] for p in parts))
    with open(os.path.join(d, "build.err"), "w") as err:
        r = subprocess.run(["morloc", "make", "-o", "nexus", "main.loc"], cwd=d, stdout=err, stderr=err)
    return d if r.returncode == 0 else None


def run(d, use, k, args, unwrap):
    try:
        r = subprocess.run(["./nexus", "--keep-null", f"{use}{k}", *args], cwd=d, capture_output=True, text=True, timeout=60)
    except subprocess.TimeoutExpired:
        return "TIMEOUT"
    if r.returncode != 0:
        broken = r.returncode < 0 or any(s in r.stderr for s in ("fatal signal", "internal error", "panicked"))
        if broken:
            return "CRASH"
        return "refused" if "run failed" in r.stderr else f"BAD CALL {r.stderr.strip()}"
    try:
        return unwrap(r.stdout.strip())
    except (ValueError, KeyError, IndexError, TypeError):
        return f"BAD OUTPUT {r.stdout.strip()}"


class Number(str):
    pass


# Numbers are kept as their text, so a result shows what was printed.
def load(s):
    return json.loads(s, parse_float=Number, parse_int=Number)


def text(v):
    if isinstance(v, Number):
        return v
    if isinstance(v, list):
        return "[" + ",".join(map(text, v)) + "]"
    return json.dumps(v)


def use(d, k, name, v, seed):
    rec = lambda x: f'{{"f":{x},"n":3}}'

    def checked(got, n, want="3"):
        return text(got) if n == want else f"BAD NEIGHBOR {n}"

    # a Str argument of its own is given without quotes
    bare = v[1:-1] if v.startswith('"') else v
    whole = lambda o: checked(load(o)["f"], load(o)["n"])
    cases = {
        "whole": ([rec(v)], whole),
        "get": ([rec(v)], lambda o: checked(*load(o))),
        "set": ([rec(seed), bare], whole),
        "build": ([bare], lambda o: checked(load(o)[0]["f"], load(o)[1])),
        "one": ([v], lambda o: text(load(o))),
        "read": ([v], lambda o: json.loads(o)),
        "list": ([f"[{v},{seed},{v}]"], lambda o: text(load(o)[0]) if load(o)[0] == load(o)[2] else f"UNEVEN {o}"),
        "opt": ([v], lambda o: text(load(o))),
        "tup": ([f"[{v},3]"], lambda o: checked(*load(o))),
        "rec": ([rec(v)], whole),
    }
    args, unwrap = cases[name]
    return run(d, name, k, args, unwrap)


shutil.rmtree("cases", ignore_errors=True)
together = [r for r in rows if not r[1]]
where = {}
d = build("all", together) if together else None
for r in together:
    where[r[0]] = d or build(f"case{r[0]}", [r])
for r in rows:
    if r[1]:
        where[r[0]] = build(f"case{r[0]}", [r])

with ThreadPoolExecutor(4) as pool:
    jobs = {}
    for k, alone, native, general, values in rows:
        if where[k]:
            for v in values:
                for name in source(k, native, general, alone)[0]:
                    jobs[k, v, name] = pool.submit(use, where[k], k, name, v, values[0])

    for job in jobs.values():
        job.result()

for d in filter(None, set(where.values())):
    os.remove(os.path.join(d, "nexus"))
    shutil.rmtree(os.path.join(d, "nexus-build"), ignore_errors=True)

for k, alone, native, general, values in rows:
    if not where[k]:
        print(f"{native} for {general}: refused at build")
        continue
    for v in values:
        got = {name: jobs[k, v, name].result() for name in source(k, native, general, alone)[0]}
        same = set(got.values())
        shown = same.pop() if len(same) == 1 else ", ".join(f"{n} {r}" for n, r in got.items())
        print(f"{native} for {general}: {v} -> {shown}")
