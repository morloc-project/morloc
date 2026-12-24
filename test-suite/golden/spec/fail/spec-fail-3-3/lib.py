class Temp:
    def __init__(self, c):
        self.c = c


def mk_temp(c):
    return Temp(c)


def temps(c):
    return [Temp(1), Temp(c)]


def strict(c):
    return from_plain(c)


def degrees(t):
    return t.c


def from_plain(c):
    if c < 0:
        raise ValueError("too cold")
    return Temp(c)


def to_plain(t):
    if t.c < 0:
        raise ValueError("too cold")
    return t.c


def pair_one(c):
    return ("a", Temp(c))


def pairs(c):
    return [("a", Temp(c)), ("b", Temp(2))]
