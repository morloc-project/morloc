def big(n): return n if n > 0 else 2 ** (70 - n)
def digits(x): return str(len(str(x)))
def same(x): return x

class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("cannot send a\0b\udc80")
    return p.n
def mkP(n): return P(n)
