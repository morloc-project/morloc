all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus pyBytes '[104,105]' > obs.txt 2>> obs.err
	./nexus cppBytes '"aGk="' >> obs.txt 2>> obs.err
	./nexus -f jsonl cppBytes '[]' >> obs.txt 2>> obs.err
	./nexus -p pyBytes '[255,254,253,252]' >> obs.txt 2>> obs.err
	./nexus maybeBytes true >> obs.txt 2>> obs.err
	./nexus maybeBytes false >> obs.txt 2>> obs.err
	./nexus aliasBytes '[1,2]' >> obs.txt 2>> obs.err
	./nexus effBytes '[1,2]' >> obs.txt 2>> obs.err
	printf 'hi' > in.bin && ./nexus parsedBytes in.bin >> obs.txt 2>> obs.err
	./nexus fixedBytes '[1,2,3,4]' >> obs.txt 2>> obs.err
	./nexus blob '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus cppBlob '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus tree '[7,8]' >> obs.txt 2>> obs.err
	./nexus listBytes '[[1],"Ag=="]' >> obs.txt 2>> obs.err
	./nexus streamBytes >> obs.txt 2>> obs.err
	./nexus -f jsonl streamBytes >> obs.txt 2>> obs.err
	./nexus streamParsed in.bin >> obs.txt 2>> obs.err
	./nexus streamBytes --count >> obs.txt 2>> obs.err && echo >> obs.txt
	./nexus maybeAlias true >> obs.txt 2>> obs.err
	./nexus appliedBytes '[1,2]' >> obs.txt 2>> obs.err
	./nexus optField true >> obs.txt 2>> obs.err
	./nexus optField false >> obs.txt 2>> obs.err
	./nexus withBytes '[1,2]' >> obs.txt 2>> obs.err
	./nexus withBytes '[1,2]' --enc >> obs.txt 2>> obs.err
	./nexus withBytes '[1,2]' --enc=enc.json >> obs.txt 2>> obs.err && cat enc.json >> obs.txt
	./nexus pyBytes "$$(./nexus pyBytes '[9,8,7]')" >> obs.txt 2>> obs.err
	./nexus --json-help 2>> obs.err | python3 show.py >> obs.txt
	./nexus --mcp-tools 2>> obs.err | python3 -c 'import json, sys; print([json.dumps(t["outputSchema"]["properties"], separators=(",", ":")) for t in json.load(sys.stdin)["tools"] if t["name"] == "blob"][0])' >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err in.bin enc.json
	rm -rf *-build *build.tmp*
