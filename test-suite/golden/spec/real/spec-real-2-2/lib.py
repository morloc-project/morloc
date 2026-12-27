def packPair(t):
    return {"a": t[0], "b": t[1]}


def unpackPair(d):
    return (d["a"], d["b"])


def inc(x):
    return x + 1


def total(d):
    return d["a"] * 100 + d["b"]


def call(f, x):
    return f(x)
