def sized(ns, sink):
    for n in ns:
        sink(list(range(n)))


def texts(sink):
    sink([["a", "b"], []])
    sink([])
    sink([["c"]])


def add_size(acc, xs):
    return acc + f"{len(xs)}:{sum(xs)} "


def add_text(acc, xs):
    return acc + "|".join(",".join(x) for x in xs) + "; "


def join(a, b):
    return a + b


def show(s):
    return s + "\n"
