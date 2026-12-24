import sys


def roll(n):
    print("ran", file=sys.stderr)
    if n > 100:
        raise ValueError("bad roll")
    return n + 100


def withS(s, n):
    return s() + n


def look(n):
    print("look", file=sys.stderr)
    return n
