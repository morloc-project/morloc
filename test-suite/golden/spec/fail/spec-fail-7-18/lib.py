import multiprocessing as mp
from concurrent.futures import ThreadPoolExecutor
from multiprocessing.pool import ThreadPool

class P:
    def __init__(self, n): self.n = n
def p_pack(n): return P(n)
def p_unpack(p):
    if p.n < 1: raise ValueError("cannot send")
    return p.n
def mk(n): return P(n)
def field(r): return r["n"]
def check(p): return p.n
def on_thread(f, xs):
    with ThreadPoolExecutor(2) as pool:
        jobs = [pool.submit(f, x) for x in xs]
        return [-1 if j.exception() else j.result() for j in jobs]
def on_thread_pool(f, xs):
    with ThreadPool(2) as pool:
        try: return pool.map(f, xs)
        except Exception: return [-1]
def on_process(f, xs):
    with mp.get_context("fork").Pool(2) as pool:
        try: return pool.map(f, xs)
        except Exception: return [-1]
