all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	MORLOC_MCP_TOKEN=secret ./nexus envOf MORLOC_MCP_TOKEN >> obs.txt 2>> obs.err
	_MORLOC_STRAY=x ./nexus envOf _MORLOC_STRAY >> obs.txt 2>> obs.err
	_MORLOC_IMMUTABLE=on ./nexus envOf _MORLOC_IMMUTABLE >> obs.txt 2>> obs.err
	./nexus envOf _MORLOC_BUILD_ID | grep -q unset && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	MORLOC_SHM=maybe ./nexus envOf PATH > bad.out 2> bad.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "MORLOC_SHM=" bad.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt
	MORLOC_NO_SHM=1 ./nexus envOf PATH > bad.out 2> bad.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "MORLOC_SHM=off" bad.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt
	env -u _MORLOC_ENV_CONTRACT _MORLOC_ENV=e ./nexus envOf PATH > bad.out 2> bad.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "_MORLOC_ENV_CONTRACT" bad.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt
	_MORLOC_ENV=e _MORLOC_ENV_CONTRACT=2 ./nexus envOf PATH > bad.out 2> bad.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "env_version 2.*upgrade morloc" bad.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt
	_MORLOC_ENV=e _MORLOC_ENV_CONTRACT=1 ./nexus envOf _MORLOC_ENV_CONTRACT >> obs.txt 2>> obs.err
	MORLOC_NO_SHM=1 morloc make -o nexus2 main.loc > make.out 2> make.err && echo UNEXPECTED >> obs.txt || echo OK >> obs.txt
	grep -q "MORLOC_SHM=off" make.err && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt
	env -u _MORLOC_ENV_CONTRACT _MORLOC_ENV=e morloc versions | grep -q '"env_version":"1.1"' && echo OK >> obs.txt || echo UNEXPECTED >> obs.txt

clean:
	rm -rf nexus nexus2 pools __pycache__ *.err *.out
	rm -rf *-build *build.tmp*
