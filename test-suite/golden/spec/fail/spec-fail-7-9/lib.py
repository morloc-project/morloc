class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("py cannot send")
    return p.n
def mk(n): return P(n)
def val(p): return p.n
def add(a, b): return a + b
