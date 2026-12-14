all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus corruptCpp ACGT 2>> obs.err >> obs.txt || echo "cpp non-member refused" >> obs.txt
	./nexus corruptCpp GATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATCGATC 2>> obs.err >> obs.txt || echo "cpp non-member in a long run refused" >> obs.txt
	./nexus badRawR 3 2>> obs.err >> obs.txt
	./nexus badRawR 4 2>> obs.err >> obs.txt || echo "raw non-member refused" >> obs.txt
	./nexus badBytesPy 3 2>> obs.err >> obs.txt
	./nexus badBytesPy 4 2>> obs.err >> obs.txt || echo "bytes non-member refused" >> obs.txt
	./nexus badNumpyPy 2 2>> obs.err >> obs.txt
	./nexus badNumpyPy 3 2>> obs.err >> obs.txt || echo "numpy non-member refused" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
