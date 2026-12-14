def pack_kids(xs):
    return xs

def unpack_kids(xs):
    return list(xs)

def _field(x, k):
    return x[k] if isinstance(x, dict) else getattr(x, k)

def _kinds(xs, out):
    out.append(type(xs).__name__)
    for t in xs:
        _kinds(_field(t, "kids"), out)
    return out

def shape(xs):
    return " ".join(_kinds(xs, []))

def shape_held(h):
    return shape(_field(h, "top")) + " | " + shape(_field(h, "rest"))
