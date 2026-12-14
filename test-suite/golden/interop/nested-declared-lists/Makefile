all:
	rm -f *.err obs.txt *.dat
	morloc make -o nexus main.loc 2> build.err
	./nexus pair '[[{"v":1,"kids":[{"v":2,"kids":[]}]},{"v":3,"kids":[]}],7]' >> obs.txt 2> obs.err
	./nexus forest '{"trees":[{"v":1,"kids":[{"v":2,"kids":[{"v":3,"kids":[]}]}]}]}' >> obs.txt 2>> obs.err
	./nexus writePair p.dat '[[{"v":1,"kids":[{"v":2,"kids":[]}]},{"v":3,"kids":[]}],7]' >> obs.txt 2>> obs.err
	./nexus readPair p.dat >> obs.txt 2>> obs.err
	./nexus writeForest f.dat '{"trees":[{"v":1,"kids":[{"v":2,"kids":[{"v":3,"kids":[]}]}]}]}' >> obs.txt 2>> obs.err
	./nexus readForest f.dat >> obs.txt 2>> obs.err
	./nexus streamForest f.dat >> obs.txt 2>> obs.err
	rm -f *.dat

clean:
	rm -rf nexus pools __pycache__ *.err *.dat
	rm -rf *-build *build.tmp*
