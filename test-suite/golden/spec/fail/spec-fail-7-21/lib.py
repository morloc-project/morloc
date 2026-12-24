class P:
    def __init__(self, n):
        self.n = n


def p_pack(n):
    return P(n)


def p_unpack(p):
    if p.n < 1:
        raise ValueError("cannot send")
    return p.n


def mk(n):
    return P(n)


def check(p):
    return p.n


def produce(f, path, sink):
    with open(path) as h:
        n = int(h.read())
    try:
        got = f(n)
    except BaseException:
        got = -1
    sink([got])


def total(xs):
    return sum(xs)
