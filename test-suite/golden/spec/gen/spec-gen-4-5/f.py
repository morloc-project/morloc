from mlc_types.local.geo import Color, Pt


def score(p):
    c = Color.Green
    return p.x + p.y + (10 if isinstance(p, Pt) and c is Color.Green else 0)
