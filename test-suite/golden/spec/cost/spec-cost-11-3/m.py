def check(name, x, y, r):
    return (r[0] + (x != y), r[1] * 10 + len(name))


def header(name, r):
    return (r[0], r[1] * 10 + len(name))


def total(r):
    return r
