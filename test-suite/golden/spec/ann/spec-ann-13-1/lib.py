import os
import sys


def total(xs):
    print("compute", file=sys.stderr)
    return sum(xs)


def spoil(path, xs):
    print("compute", file=sys.stderr)
    os.utime(path)
    return sum(xs)


def drain(xs):
    return sum(xs)
