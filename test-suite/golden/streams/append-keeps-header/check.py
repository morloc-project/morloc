# Print the header's schema text and how often each spelling occurs.
import struct, sys

path, kept, other = sys.argv[1], sys.argv[2].encode(), sys.argv[3].encode()
data = open(path, "rb").read()
meta = 32
length = struct.unpack("<I", data[meta + 4:meta + 8])[0]
text = data[meta + 8:meta + 8 + length].rstrip(b"\0").decode()
print("header", text)
print("kept", data.count(kept), "other", data.count(other))
