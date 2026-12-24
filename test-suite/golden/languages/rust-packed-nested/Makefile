all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus bare 2; ./nexus listed 2; ./nexus maybe 0; ./nexus maybe 2; ./nexus nested 2; } > obs.txt 2> obs.err
