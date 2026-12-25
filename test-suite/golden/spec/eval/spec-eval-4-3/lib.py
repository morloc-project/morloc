import sys


def chk(n):
    if n < 1:
        raise ValueError("bad")
    return n


def add(a, b):
    return a + b


def noted(n):
    print("note: ran", file=sys.stderr, flush=True)
    return chk(n)
