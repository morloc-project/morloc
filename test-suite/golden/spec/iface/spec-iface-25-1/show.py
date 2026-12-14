import json
import sys

d = json.load(sys.stdin)
for c in d["commands"]:
    for a in c["arguments"]:
        print(c["name"], a["name"], json.dumps(a["type"]["structure"], separators=(",", ":")))
    print(c["name"], "return", json.dumps(c["return"]["type"]["structure"], separators=(",", ":")))
