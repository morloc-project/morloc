def reads_of(b, n, length, at, bad, byte):
    out = []
    for i in range(n):
        s = bytearray(("ACGT" * (length // 4 + 10 * b + 8))[: 10 * b + i % 7 + length], "ascii")
        if i == at:
            s[bad] = byte
        out.append(bytes(s))
    return out
