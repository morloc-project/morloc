import sys


def note(s):
    print("note: " + s, file=sys.stderr, flush=True)


def touch(t):
    note("touch")
    return t[1]


def add(a, b):
    return a + b
