all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus area --tag abc >> obs.txt 2>> obs.err
	./nexus area --num 4 >> obs.txt 2>> obs.err
	./nexus --json-help 2>> obs.err | grep -o '"wire": "[^"]*"' >> obs.txt
	python3 -c "import json; a = json.load(open('nexus-build/manifest.json'))['commands'][0]['args'][0]; print([f['schema'] for arm in a['arms'] for f in arm['fields']])" >> obs.txt

clean:
	rm -rf nexus nexus-build pools __pycache__ *.err
	rm -rf *-build *build.tmp*
