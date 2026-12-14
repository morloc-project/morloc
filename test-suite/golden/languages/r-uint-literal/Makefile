all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus big 1 >> obs.txt 2>> obs.err || echo error >> obs.txt
	./nexus bigU64 1 >> obs.txt 2>> obs.err || echo error >> obs.txt

clean:
	rm -rf nexus pools
	rm -rf *-build *build.tmp*
	rm -f *.err
