def feat(a, b):
    return [0] * ((len(b) - len(a) + 1) // 2)


def back(a):
    return [0] * ((len(a) - 7) // 2 + 9)


def half(n):
    return [0] * (n // 2)


def bins(d, a):
    return [0] * ((len(a) + d - 1) // d)
