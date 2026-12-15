all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus seqCpp GATTACA >> obs.txt 2>> obs.err
	./nexus symCpp "T" >> obs.txt 2>> obs.err
	./nexus textCpp GAT >> obs.txt 2>> obs.err
	./nexus bytesCpp AC >> obs.txt 2>> obs.err
	./nexus nestCpp '[7,["AC","","T"],"G"]' >> obs.txt 2>> obs.err
	./nexus seqPy GATTACA >> obs.txt 2>> obs.err
	./nexus symPy "T" >> obs.txt 2>> obs.err
	./nexus textPy GAT >> obs.txt 2>> obs.err
	./nexus bytesPy AC >> obs.txt 2>> obs.err
	./nexus nestPy '[7,["AC","","T"],"G"]' >> obs.txt 2>> obs.err
	./nexus seqR GATTACA >> obs.txt 2>> obs.err
	./nexus symR "T" >> obs.txt 2>> obs.err
	./nexus textR GAT >> obs.txt 2>> obs.err
	./nexus bytesR AC >> obs.txt 2>> obs.err
	./nexus nestR '[7,["AC","","T"],"G"]' >> obs.txt 2>> obs.err
	./nexus seqRust GATTACA >> obs.txt 2>> obs.err
	./nexus symRust "T" >> obs.txt 2>> obs.err
	./nexus textRust GAT >> obs.txt 2>> obs.err
	./nexus bytesRust AC >> obs.txt 2>> obs.err
	./nexus nestRust '[7,["AC","","T"],"G"]' >> obs.txt 2>> obs.err
	./nexus seqNexus GATTACA >> obs.txt 2>> obs.err
	./nexus symNexus "T" >> obs.txt 2>> obs.err
	./nexus textNexus GAT >> obs.txt 2>> obs.err
	./nexus bytesNexus AC >> obs.txt 2>> obs.err
	./nexus nestNexus '[7,["AC","","T"],"G"]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
