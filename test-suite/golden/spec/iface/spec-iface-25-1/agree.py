import json
import random
import re
import subprocess
import sys

help_ = json.load(sys.stdin)

cases = ["", "aGk=", "aGk", "aG=", "aGk==", "QR==", "QQ==", "+/8=", "-_8", "+_8=",
         "a", "aG k=", "!!!", "AAAA", "AAAAA", "AAAAAA=", "a===", "=", "AQID", "_w",
         "AQIDBA==", "AQIDBA", "AQIDBAU", "AQIDBAU=", "AQIDBQ", "-_-_-w"]
rng = random.Random(25)
for _ in range(60):
    cases.append("".join(rng.choice("AQgwEb+/-_=") for _ in range(rng.randint(0, 9))))

for name in ["bytes", "fixedBytes"]:
    cmd = next(c for c in help_["commands"] if c["name"] == name)
    arms = cmd["arguments"][0]["type"]["structure"]["anyOf"]
    pattern = re.compile(next(a for a in arms if a["type"] == "string")["pattern"])

    def reads(s):
        r = subprocess.run(["./nexus", name, json.dumps(s)], capture_output=True)
        return r.returncode == 0

    disagree = [s for s in cases if bool(pattern.search(s)) != reads(s)]
    print(name, "pattern and reader agree on", len(cases) - len(disagree), "of", len(cases))
    for s in disagree:
        print("disagree:", json.dumps(s))
