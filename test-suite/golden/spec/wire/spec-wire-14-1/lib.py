def count_a(xs):
    return sum(1 for x in xs if x.value == ord("A"))


def as_bytes(xs):
    return bytes(x.value for x in xs)
