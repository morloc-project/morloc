import sys


def roll(n):
    print("ran", file=sys.stderr)
    if n > 100:
        raise ValueError("bad roll")
    return n + 100
