SIZES = [0, 25000000, 50000000, 100000000]
DIRS = [("Rs", "Cpp", "rs->cpp"), ("Cpp", "Rs", "cpp->rs")]


def run(b):
    b.make()
    xs = SIZES[:2] if b.quick else SIZES
    for src, dst, label in DIRS:
        slopes = {}
        for kind in ("u8", "dna"):
            _, slope, _ = b.sweep_linear("XL-5", f"{kind}:{label}", xs,
                                         lambda n, k=kind: ["./nexus", f"{k}{src}{dst}", str(n)],
                                         "element", b_unit="ns")
            slopes[kind] = slope
        b.record("XL-5", f"{label}.ratio", slopes["dna"] / slopes["u8"], "x",
                 "per-element slope of [DNA] over [U8]")
