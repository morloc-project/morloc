all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus --json-help 2>> obs.err | python3 show.py > obs.txt
	./nexus --json-help 2>> obs.err | python3 agree.py >> obs.txt
	./nexus --mcp-tools 2>> obs.err | python3 -c 'import json, sys; print(json.dumps(json.load(sys.stdin)["tools"][2]["inputSchema"]["properties"], separators=(",", ":")))' >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
