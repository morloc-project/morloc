all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	for c in first last given; do for b in true false; do ./nexus $$c $$b '[1,2,3]'; done; done >> obs.txt 2>> obs.err
