def pack_foo(xs):
    return {"xs": list(xs)}


def unpack_foo(d):
    return d["xs"]


def mk(x):
    return {"xs": [x, x]}
