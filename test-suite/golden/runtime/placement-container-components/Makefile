all:
	rm -f *.err obs.txt
	morloc dump placement main.loc 2> build.err > obs.txt
	morloc make -o nexus main.loc 2>> build.err
	./nexus pick 10 >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
