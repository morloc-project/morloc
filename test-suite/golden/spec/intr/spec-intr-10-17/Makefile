all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus bytesCpp "$$(printf 'A\303\251')" >> obs.txt 2>> obs.err
	./nexus nestCpp '[7,["GA",""],"T"]' >> obs.txt 2>> obs.err
	./nexus recCpp '{"name":"s","body":"AC"}' >> obs.txt 2>> obs.err
	./nexus bytesPy "$$(printf 'A\303\251')" >> obs.txt 2>> obs.err
	./nexus nestPy '[7,["GA",""],"T"]' >> obs.txt 2>> obs.err
	./nexus recPy '{"name":"s","body":"AC"}' >> obs.txt 2>> obs.err
	./nexus bytesR "$$(printf 'A\303\251')" >> obs.txt 2>> obs.err
	./nexus nestR '[7,["GA",""],"T"]' >> obs.txt 2>> obs.err
	./nexus recR '{"name":"s","body":"AC"}' >> obs.txt 2>> obs.err
	./nexus bytesRust "$$(printf 'A\303\251')" >> obs.txt 2>> obs.err
	./nexus nestRust '[7,["GA",""],"T"]' >> obs.txt 2>> obs.err
	./nexus recRust '{"name":"s","body":"AC"}' >> obs.txt 2>> obs.err
	./nexus bytesNexus "$$(printf 'A\303\251')" >> obs.txt 2>> obs.err
	./nexus nestNexus '[7,["GA",""],"T"]' >> obs.txt 2>> obs.err
	./nexus recNexus '{"name":"s","body":"AC"}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
