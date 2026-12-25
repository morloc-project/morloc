import json
import sys

for e in json.load(sys.stdin):
    impls = sorted((i["module"], i["lang"], i["foreign"]) for i in e.get("implementations", []))
    print(e["module"], e["kind"], e["name"], "|", e["decl"], "|", e["desc"], "|", e.get("declared_in"), e.get("line"), impls)
