from mlc_types.local.main import Color

def py_held(k):
    return {"xs": [float(k), 1.5], "name": "py", "n": k, "flag": True, "color": Color.Red,
            "pair": (k, "p"), "opt": None, "inner": {"ys": [k], "tag": "t"}, "rows": []}

def py_sum(xs):
    return float(sum(xs))
