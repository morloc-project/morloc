def roll(n): return n + 100
def boom(n):
    if n < 1: raise ValueError("boom")
    return n
def add(a, b): return a + b
def total(p): return p[0] + p[1]
def sumL(xs): return sum(xs)
class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("cannot send")
    return p.n
def mkP(n): return P(n)
def valP(p): return p.n
