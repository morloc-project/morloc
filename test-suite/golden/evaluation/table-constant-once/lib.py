import sys
import pyarrow as pa


def mk(n):
    print("mk ran", file=sys.stderr, flush=True)
    return pa.table({"x": list(range(n))})


def rows(t, i):
    return t.num_rows + i


def check(n):
    if n < 1:
        raise ValueError("bad")
    return n
