all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	MORLOC_MCP_TOKEN=secret ./nexus envOf MORLOC_MCP_TOKEN >> obs.txt 2>> obs.err
	_MORLOC_STRAY=x ./nexus envOf _MORLOC_STRAY >> obs.txt 2>> obs.err
	_MORLOC_IMMUTABLE=on ./nexus envOf _MORLOC_IMMUTABLE >> obs.txt 2>> obs.err
	./nexus envOf _MORLOC_BUILD_ID | grep -q unset && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	MORLOC_SHM=maybe ./nexus envOf PATH > bad.out 2> bad.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "MORLOC_SHM=" bad.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err *.out
	rm -rf *-build *build.tmp*
