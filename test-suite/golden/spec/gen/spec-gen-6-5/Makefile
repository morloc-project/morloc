all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus yearCpp '{"parse":{"format":"%Y","offset":0,"year":2020},"n":5}' > obs.txt 2> obs.err
	./nexus yearRust '{"parse":{"format":"%Y","offset":0,"year":2020},"n":5}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
