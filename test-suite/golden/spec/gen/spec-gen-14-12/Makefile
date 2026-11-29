all:
	rm -f *.err obs.txt *.pkt
	morloc make -o nexus main.loc 2> build.err
	./nexus roundTrip t.pkt 5 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *.pkt *-build *build.tmp*
