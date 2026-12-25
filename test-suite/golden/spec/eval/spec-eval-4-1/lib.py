import sys


def boom(x):
    raise ValueError("native")


def add(x, y):
    return x + y


def total(p):
    return p[0] + p[1]


def note(p):
    sys.stderr.write("noted\n")
    return p[1]
