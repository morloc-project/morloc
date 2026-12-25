all:
	rm -f obs.txt *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus moved >> obs.txt 2>> obs.err
	./nexus both >> obs.txt 2>> obs.err
	./nexus own >> obs.txt 2>> obs.err
	./nexus readMoved ZCGT >> obs.txt 2>> obs.err
	./nexus readMoved ACGT >> obs.txt 2>> obs.err || echo "A refused" >> obs.txt
	./nexus shapeOrder >> obs.txt 2>> obs.err
	./nexus shapeField >> obs.txt 2>> obs.err

clean:
	rm -rf nexus nexus-build *.err
