def roll(w, xs):
    return [sum(xs[i:i+w]) for i in range(len(xs) - w + 1)]
