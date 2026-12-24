import sys
import pyarrow as pa


def mk(n):
    return pa.table({"x": list(range(n))})


def rows(t, i):
    return t.num_rows + i


def note(s):
    print("note: " + s, file=sys.stderr, flush=True)


def boom(n):
    if n < 1:
        raise ValueError("boom")
    return n


def add(a, b):
    return a + b
