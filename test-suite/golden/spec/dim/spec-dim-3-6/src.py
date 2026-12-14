def chain(xs, ys):
    return [0] * (len(ys) - len(xs) + 3)

def top(t):
    return t["v"]

def kids(t):
    return len(t["kids"])
