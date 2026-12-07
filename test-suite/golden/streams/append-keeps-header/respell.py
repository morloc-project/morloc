# Rewrite a file's schema text to an equivalent spelling of the same
# length, so every offset in the file still holds.
import sys

path, old, new = sys.argv[1], sys.argv[2].encode(), sys.argv[3].encode()
assert len(old) == len(new)
data = open(path, "rb").read()
assert old in data, "schema text not found"
open(path, "wb").write(data.replace(old, new))
