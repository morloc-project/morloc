all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus shape '[{"v":1,"kids":[{"v":2,"kids":[]}]}]' >> obs.txt 2> obs.err
	./nexus shapeHeld '{"top":[{"v":1,"kids":[]}],"rest":[{"v":2,"kids":[{"v":3,"kids":[]}]}]}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
