"""Write a random program that reads nested tuples and records by getters.

gen.py SEED LANG DIR writes DIR/p.loc and DIR/exp.json, a list of
[function, argument, result]. Each function sums what it reads of one value,
by getters of getters, getters of a path, and getters of two fields.
"""
import json
import os
import random
import sys

seed, lang, out = int(sys.argv[1]), sys.argv[2], sys.argv[3]
R = random.Random(seed)
records = []


def make_type(depth):
    k = R.random()
    if depth == 0 or k < .15:
        return R.choice(["Int", "Int", "Str", "[Int]"])
    if k < .7:
        return ("tuple", [make_type(depth - 1) for _ in range(R.randint(2, 3))])
    i = len(records)
    records.append(None)
    fs = [(f"k{j}x{i}", make_type(depth - 1)) for j in range(R.randint(2, 3))]
    records[i] = (f"Rec{i}", fs)
    return ("record", f"Rec{i}")


def show(t):
    if isinstance(t, str):
        return t
    return "(" + ", ".join(map(show, t[1])) + ")" if t[0] == "tuple" else t[1]


def fields(t):
    if isinstance(t, str):
        return []
    if t[0] == "tuple":
        return [(str(i), x) for i, x in enumerate(t[1])]
    return dict(records)[t[1]]


def make_value(t):
    if t == "Int":
        return R.randint(0, 9)
    if t == "Str":
        return R.choice(["ab", "cde", ""])
    if t == "[Int]":
        return [R.randint(0, 9) for _ in range(R.randint(0, 3))]
    if t[0] == "tuple":
        return [make_value(x) for x in t[1]]
    return {k: make_value(x) for k, x in fields(t)}


def make_path(t):
    p = []
    while fields(t) and (not p or R.random() < .8):
        k, t = R.choice(fields(t))
        p.append(k)
    return p, t


def read(v, p):
    for k in p:
        v = v[int(k)] if isinstance(v, list) else v[k]
    return v


def getters(p):
    """a path split at random into getters applied one after another"""
    e, i = "s", 0
    while i < len(p):
        n = R.choice([1, 1, 2])
        e = "." + ".".join(p[i:i + n]) + " " + (e if e == "s" else f"({e})")
        i += n
    return e


def pair(v, root):
    """a getter of two fields, one of which is then read"""
    p, t = make_path(root)
    if len(fields(t)) < 2:
        return None
    two = R.sample(fields(t), 2)
    j = R.randint(0, 1)
    e = f".{j} (.(.{two[0][0]},.{two[1][0]}) ({getters(p)}))"
    return e, two[j][1], read(v, p + [two[j][0]])


def as_int(e, t, v):
    if t == "Int":
        return e, v
    if t == "Str":
        return f"length [{e}]", 1
    if t == "[Int]":
        return f"length ({e})", len(v)
    k, u = R.choice(fields(t))
    return as_int(f".{k} ({e})", u, read(v, [k]))


functions, expected = [], []
for n in range(12):
    t = make_type(3)
    while not fields(t):
        t = make_type(3)
    v, terms, total = make_value(t), [], 0
    for _ in range(R.randint(2, 4)):
        got = pair(v, t) if R.random() < .3 else None
        if got is None:
            p, u = make_path(t)
            got = getters(p), u, read(v, p)
        e, x = as_int(*got)
        terms.append(e)
        total += x
    functions.append(f"f{n} :: {show(t)} -> Int\nf{n} s = {' + '.join(terms)}\n")
    expected.append([f"f{n}", json.dumps(v), total])

os.makedirs(out, exist_ok=True)
with open(f"{out}/p.loc", "w") as f:
    f.write(f"module main ({', '.join(x[0] for x in expected)})\nimport root-{lang}\n")
    for name, fs in records:
        f.write(f"record {name} where\n" + "".join(f"  {k} :: {show(x)}\n" for k, x in fs))
    f.write("".join(functions))
with open(f"{out}/exp.json", "w") as f:
    json.dump(expected, f)
