all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus parsed 42; ./nexus parsed x 2>&1; } > obs.txt 2> obs.err
