all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaPy '{"v":1,"kids":[{"v":2,"kids":[]}]}' >> obs.txt 2> obs.err
	./nexus pure '{"v":1,"kids":[{"v":2,"kids":[]}]}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
