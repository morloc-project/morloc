all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus underLambda 5 2>&1; ./nexus tried 0; } > obs.txt 2> obs.err
