all:
	morloc make -o nexus main.loc 2> build.err
	./nexus order '[[1,2,3],4]' > obs.txt 2> ok.err
	./nexus order '[[1,2],4]' >> obs.txt 2> obs.err || echo "fails" >> obs.txt
	grep -o "note: .*" obs.err >> obs.txt
