all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus kindCol '["Blue","Red","Green"]' > obs.txt 2> obs.err
	./nexus kindInt '[1,2]' >> obs.txt 2>> obs.err
	./nexus roundCol '["Blue","Red","Green"]' >> obs.txt 2>> obs.err
	./nexus kindShades '["Dark","Light"]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools
	rm -rf *-build *build.tmp*
	rm -f *.err
