all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus constTwice 1 2; ./nexus constOnce 1; ./nexus whereTwice 0 3; ./nexus whereTwice 2 3; ./nexus dataTwice 1; ./nexus dataTwice 2; ./nexus beside 3; ./nexus held 0; ./nexus held 1; } > obs.txt 2> obs.err
