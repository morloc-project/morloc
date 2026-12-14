# A UInt is 64-bit: a default past 2^64-1 is refused at build time, the
# largest one builds and runs.

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus g > obs.txt 2>> obs.err
	morloc make -o over over.loc 2> over.err; echo "over exit $$?" >> obs.txt
	grep -c "out of range" over.err >> obs.txt

clean:
	rm -rf nexus over pools log __pycache__ *.err
	rm -rf *-build *build.tmp*
