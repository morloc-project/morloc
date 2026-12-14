import json
import sys

d = json.load(sys.stdin)
for c in d["commands"]:
    print(c["name"], json.dumps(c["return"]["type"]["structure"], separators=(",", ":")))
