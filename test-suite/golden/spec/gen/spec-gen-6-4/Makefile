all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus fmtLenCpp '{"format":"%Y","offset":0,"year":2020}' > obs.txt 2> obs.err
	./nexus totalCpp '{"xs":[1,2,3],"label":"ab"}' >> obs.txt 2>> obs.err
	./nexus fmtLenRust '{"format":"%Y","offset":0,"year":2020}' >> obs.txt 2>> obs.err
	./nexus totalRust '{"xs":[1,2,3],"label":"ab"}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
