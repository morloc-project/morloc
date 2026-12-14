all:
	rm -f *.err obs.txt
	morloc make -o nexus edge.loc 2> build.err && ./nexus f '[]' >> obs.txt 2> obs.err || echo "edge rejected" >> obs.txt
	rm -rf nexus nexus-build pools
	morloc make -o nexus deep.loc 2> deep.err && echo "deep built" >> obs.txt || grep -o "nests 129 levels deep" deep.err >> obs.txt
	rm -rf nexus nexus-build pools
	morloc make -o nexus load.loc 2> load.err && echo "load built" >> obs.txt || grep -o "levels deep; the runtime reads at most 128" load.err >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
