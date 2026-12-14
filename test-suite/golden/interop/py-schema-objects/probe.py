import sys
import pymorloc


def addP(a, b):
    return a + b


def applyP(f, x):
    return f(x)


def _codec_schemas(codec):
    # Every schema a codec holds: a bare schema, or the schema of a closure
    # or wire codec and those of its parts.
    if isinstance(codec, tuple) and codec and codec[0] == "__mlc_closure__":
        yield codec[1]
        for c in codec[2]:
            yield from _codec_schemas(c)
        yield from _codec_schemas(codec[3])
    elif isinstance(codec, tuple) and codec and codec[0] == "__mlc_wire__":
        yield codec[1]
    else:
        yield codec


def _refuses(f):
    try:
        f()
    except BaseException as e:
        return "refused (%s)" % type(e).__name__
    return "accepted"


def probe(n):
    pool = sys.modules["__main__"]
    S = pymorloc.Schema
    out = []
    table = pool.mlc_schema_table
    out.append("table entries are schema objects: %s" % all(type(s) is S for s in table))
    out.append("closure tuple schema is a table entry: %s" % any(pool.mlc_closure_schema is s for s in table))
    codecs = [c for caps, bnds in pool.mlc_closure_table.values() for c in caps + bnds]
    schemas = [s for c in codecs for s in _codec_schemas(c)]
    out.append("closure codecs: %d, all table entries: %s" % (len(codecs), all(any(s is t for t in table) for s in schemas)))
    entries = [("i4", None), ("<dict>m11ai4", "m11ai4")]
    [i4, rec] = pymorloc.schema_table(entries)
    again = pymorloc.schema_table(entries)
    out.append("str of a root: %s %s" % (str(i4), str(rec)))
    out.append("one table per content: %s" % (again[0] is i4 and again[1] is rec))
    out.append("round trip: %s" % pymorloc.get_value(pymorloc.put_value(n, i4), i4))
    out.append("record round trip: %s" % pymorloc.get_value(pymorloc.put_value({"a": n}, rec), rec))
    out.append("text schema: %s" % _refuses(lambda: pymorloc.put_value(n, "i4")))
    out.append("text schema to unpack: %s" % _refuses(lambda: pymorloc.mlc_unpack("i4", b"")))
    out.append("text schema to cache_store: %s" % _refuses(lambda: pymorloc.cache_store(0, "x", b"", "i4")))
    out.append("schema text list to cache_key_compute: %s" % _refuses(lambda: pymorloc.cache_key_compute(0, [b""], "i4")))
    out.append("unequal lists to cache_key_compute: %s" % _refuses(lambda: pymorloc.cache_key_compute(0, [b""], [])))
    out.append("schema text list to debug_record_frame: %s" % _refuses(lambda: pymorloc.debug_record_frame(0, "", "", "py", [], "i4")))
    out.append("unequal lists to debug_record_frame: %s" % _refuses(lambda: pymorloc.debug_record_frame(0, "", "", "py", [b""], [])))
    out.append("text table entry: %s" % _refuses(lambda: pymorloc.schema_table(["i4"])))
    out.append("pair of two types: %s" % _refuses(lambda: pymorloc.schema_table([("i4", "f8")])))
    return "\n".join(out)
