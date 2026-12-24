all:
	morloc make -o nexus main.loc 2> build.err
	{ ./nexus named 1; ./nexus inside 1; ./nexus inside 0; } > obs.txt 2> obs.err
	./nexus named 0 >> obs.txt 2> named.err || echo "named 0 fails" >> obs.txt
