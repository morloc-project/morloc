def odd(n): return [object()] if n > 5 else [n]
def size(xs): return len(xs)
def mk(n): return lambda x: x + n
def tick(n): pass
def chk(n):
    if n > 100:
        raise ValueError("too big")
    return n
def inc(n): return n + 1
