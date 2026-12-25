import sys


def roll(x):
    return x


def neg(x):
    return -x


def add(x, y):
    return x + y


def work(x):
    sys.stderr.write("work\n")
    return x


def boom(x):
    raise ValueError("native")


def touch(x):
    return None
