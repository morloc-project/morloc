import sys
def mk(n):
    print("mk", file=sys.stderr)
    if n < 1:
        raise ValueError("mk")
    return lambda x: x + n
def mk2(n):
    if n < 1:
        raise ValueError("mk2")
    return lambda x, y: x + y + n
def add(a, b): return a + b
def ap(f, x): return f(x)
