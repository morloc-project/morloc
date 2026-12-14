all:
	rm -f *.err obs.txt odd.bin
	morloc make -o nexus main.loc 2> build.err
	printf '\000"\\a\377' > odd.bin
	./nexus taggedR '{"label":"x","odd":"\u0000a"}' 2>> obs.err >> obs.txt
	./nexus taggedR '{"label":"x\u0000","odd":"a"}' 2>> obs.err >> obs.txt || echo "NUL in an R string refused" >> obs.txt
	./nexus seqCpp GATTACA 2>> obs.err >> obs.txt
	./nexus seqCpp GATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATC 2>> obs.err >> obs.txt
	./nexus vecCpp CCGA 2>> obs.err >> obs.txt
	./nexus oneCpp T 2>> obs.err >> obs.txt
	./nexus --keep-null maybeCpp null 2>> obs.err >> obs.txt
	./nexus maybeCpp G 2>> obs.err >> obs.txt
	./nexus recCpp '{"name":"r3","bases":"TA"}' 2>> obs.err >> obs.txt
	./nexus oddCpp odd.bin 2>> obs.err >> obs.txt
	./nexus litCpp 1 2>> obs.err >> obs.txt
	./nexus complCpp GATTACA 2>> obs.err >> obs.txt
	./nexus litR 1 2>> obs.err >> obs.txt
	./nexus complR GATTACA 2>> obs.err >> obs.txt
	./nexus litPy 1 2>> obs.err >> obs.txt
	./nexus complPy GATTACA 2>> obs.err >> obs.txt
	./nexus seqR GATTACA 2>> obs.err >> obs.txt
	./nexus vecR TTGA 2>> obs.err >> obs.txt
	./nexus oneR C 2>> obs.err >> obs.txt
	./nexus --keep-null maybeR null 2>> obs.err >> obs.txt
	./nexus maybeR A 2>> obs.err >> obs.txt
	./nexus recR '{"name":"r2","bases":"GG"}' 2>> obs.err >> obs.txt
	./nexus oddR odd.bin 2>> obs.err >> obs.txt
	./nexus countR AACGA 2>> obs.err >> obs.txt
	./nexus seqPy GATTACA 2>> obs.err >> obs.txt
	./nexus vecPy ACGT 2>> obs.err >> obs.txt
	./nexus vecPy ACG 2>> obs.err >> obs.txt || echo "short vector refused" >> obs.txt
	./nexus onePy G 2>> obs.err >> obs.txt
	./nexus --keep-null maybePy null 2>> obs.err >> obs.txt
	./nexus maybePy T 2>> obs.err >> obs.txt
	./nexus recPy '{"name":"r1","bases":"CAT"}' 2>> obs.err >> obs.txt
	./nexus oddPy odd.bin 2>> obs.err >> obs.txt
	./nexus bigPy 0123456789abcdefgh 2>> obs.err >> obs.txt
	./nexus countPy AACGA 2>> obs.err >> obs.txt
	./nexus bytesPy TTAG 2>> obs.err >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err odd.bin
	rm -rf *-build *build.tmp*
