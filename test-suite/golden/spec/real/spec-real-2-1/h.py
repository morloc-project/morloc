def pmap(f, xs):
    return [f(x) for x in xs]
def pwrap(s):
    return "p(" + s + ")"
def pshow(x):
    return "py%g" % x
def pfold(f, x, ys):
    for y in ys:
        x = f(x, y)
    return x
def padd(x, y):
    return x + y
def pmapE(f, xs):
    return [f(x) for x in xs]
