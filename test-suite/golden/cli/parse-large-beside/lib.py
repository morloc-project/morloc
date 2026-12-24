import pyarrow as pa

def rd(path):
    with open(path) as h:
        return [int(l) for l in h]

def both(a, b):
    return sum(a) + sum(b)

def rdt(path):
    return pa.table({"x": pa.array(rd(path), pa.int64())})

def rows(a, b):
    return sum(a["x"].to_pylist()) + sum(b["x"].to_pylist())

def mk(n):
    return pa.table({"x": pa.array([n] * 3, pa.int64())})
