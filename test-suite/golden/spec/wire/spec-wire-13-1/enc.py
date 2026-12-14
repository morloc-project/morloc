def same(xs):
    return xs

def maybe(b):
    return [104, 105] if b else None

def same4(xs):
    return xs

def blob(xs):
    return {"packed": xs, "plain": xs}

def tree(xs):
    return {"label": xs, "kids": [{"label": xs[:1], "kids": []}]}

def read_bytes(path):
    with open(path, "rb") as f:
        return list(f.read())

def opt(b):
    return {"o": [1, 2] if b else None, "p": [3]}

def count(xs):
    return str(len(xs))
