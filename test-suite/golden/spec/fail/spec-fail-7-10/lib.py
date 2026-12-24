class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("x" * 20000)
    return p.n
def long(n): return P(n)
def strLen(s): return len(s)
def big(n): return n if n > 0 else 2**70
def boom(n):
    if n < 1: raise ValueError("boom ran")
    return n
def pyShow(n): return "big" if n > 2**60 else str(n)
def add(a, b): return a + b
