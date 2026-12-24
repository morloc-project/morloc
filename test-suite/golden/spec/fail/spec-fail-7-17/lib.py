class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n is None: raise ValueError("cannot send")
    return p.n
def mk(n): return P(n)
def bad(p):
    if p.n < 1:
        p.n = None
        raise ValueError("bad")
    return p.n
