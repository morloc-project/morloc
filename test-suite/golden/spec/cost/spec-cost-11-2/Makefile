all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	for c in composed 'branched true' 'branched false' bound boundTwice named labeled; do ./nexus $$c 1 '[1,2]'; done >> obs.txt 2>> obs.err
	for a in 1 2; do ./nexus chosen $$a '[1,2]'; done >> obs.txt 2>> obs.err
	./nexus viaRecord 2.0 '[1,2]' >> obs.txt 2>> obs.err
