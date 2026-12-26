import sys


def mk(k):
    print("mk", k, file=sys.stderr)
    return [0] * k


def restOf(k, v, a):
    return a


def none(k, vs):
    return []


def none1(vs):
    return []


def span(lo, hi, vs):
    return ([0], [0])


def count(vs, *a):
    return len(vs)


def some(k):
    return [0]
