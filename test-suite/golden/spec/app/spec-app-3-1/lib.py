import sys

def note(s):
    print("note: " + s, file=sys.stderr, flush=True)

def chk(n):
    note("chk")
    if n < 1:
        raise ValueError("bad")
    return n

def act(a, b):
    note("act")
    return a + b

def done(n):
    note("done")
    return n

def add(a, b):
    return a + b

def inc(n):
    return n + 1

def dec(n):
    return n - 1
