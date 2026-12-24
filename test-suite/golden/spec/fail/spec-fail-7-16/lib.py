class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("cannot send")
    return p.n
def big(n): return P(n)
def check(p):
    if p.n == 1: raise ValueError("one")
    return p.n
def attempt(f, x):
    try: return f(x)
    except Exception: return -1
def attempt_all(f, x):
    try: return f(x)
    except: return -1
