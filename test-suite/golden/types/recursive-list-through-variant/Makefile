all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus runC '[[1,{"Box":[[]]}]]' >> obs.txt 2> obs.err
	./nexus runC '[[1,{"Box":[[[2,{"Box":[[]]}]]]}]]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err
	rm -rf *-build *build.tmp*
