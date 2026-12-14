all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus chain '[1,2]' '[1,2,3]' > obs.txt 2> obs.err
	./nexus chain '[1,2,3]' '[1]' >> obs.txt 2>&1 || true
	./nexus top '{"v":[1,2,3],"kids":[{"v":[4,5],"kids":[]}]}' >> obs.txt 2>> obs.err
	./nexus top '{"v":[1,2,3],"kids":[{"v":[4,5,6],"kids":[]}]}' > top.err 2>&1 && echo UNEXPECTED >> obs.txt || echo REFUSED >> obs.txt
	morloc make -o unused unused.loc 2> unused.err
	./unused f '{"label":"a","kids":[{"label":"b","kids":[]},{"label":"c","kids":[]}]}' >> obs.txt 2>> obs.err
	morloc make -o twoparam twoparam.loc 2> twoparam.err
	./twoparam top '{"v":[1.5,2.5,3.5],"kids":[{"v":[4.5,5.5],"kids":[]}]}' >> obs.txt 2>> obs.err
	./twoparam top '{"v":[1.5,2.5,3.5],"kids":[{"v":[4.5],"kids":[]}]}' > twoparam-run.err 2>&1 && echo UNEXPECTED >> obs.txt || echo REFUSED >> obs.txt

clean:
	rm -rf nexus unused twoparam pools *err __pycache__
	rm -rf *-build *build.tmp*
