def same(x):
    return {k: v for k, v in x.items() if v is not None}


def make(how):
    return {
        "short": {"name": "p"},
        "nested": {"name": "p", "at": {"line": 1}},
        "missing": {"note": "p"},
        "unknown": {"name": "p", "nota": "x"},
        "inner": {"name": "p", "at": {"line": 1, "row": 2}},
    }[how]
