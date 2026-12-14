all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus area --circle 2.0 >> obs.txt 2>> obs.err
	./nexus area --circle 2.0 --doubled >> obs.txt 2>> obs.err
	./nexus area --square large >> obs.txt 2>> obs.err
	./nexus area --square large -d >> obs.txt 2>> obs.err
	# The action's entry takes the command's arguments, each arm field with
	# its own schema.
	python3 -c "import json; cs = {c['name']: c['args'] for c in json.load(open('nexus-build/manifest.json'))['commands']}; print(cs['mlcp_area_doubled'] == cs['area'])" >> obs.txt

clean:
	rm -rf nexus nexus-build pools __pycache__ *.err
	rm -rf *-build *build.tmp*
