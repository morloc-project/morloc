import json
import sys

for r in json.load(sys.stdin):
    print(r["key"], r["kind"], r["version"], r["library"], "install_time" in r)
