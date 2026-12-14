all:
	rm -f *.err obs.txt
	morloc make -o nexus-cpp main-cpp.loc 2> build-cpp.err
	./nexus-cpp score '{"x":1,"y":2}' >> obs.txt 2>> obs.err
	morloc make -o nexus-rust main-rust.loc 2> build-rust.err
	./nexus-rust score '{"x":1,"y":2}' >> obs.txt 2>> obs.err
	morloc make -o nexus-py main-py.loc 2> build-py.err
	./nexus-py score '{"x":1,"y":2}' >> obs.txt 2>> obs.err
	morloc make -o nexus-moved main-moved.loc 2> build-moved.err
	./nexus-moved score '{"x":1,"y":2}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus-* *-build *build.tmp* *.err __pycache__
