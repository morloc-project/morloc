all:
	: > obs.txt
	rm -f *.err z.json n.txt q.txt v.pkt w.pkt
	morloc make -o nexus main.loc 2> build.err
	./nexus roundTrip z.json >> obs.txt 2>> obs.err
	printf 'null\n' > n.txt
	./nexus wrap n.txt >> obs.txt 2>> obs.err
	printf '"null"\n' > q.txt
	./nexus wrap q.txt >> obs.txt 2>> obs.err
	./nexus -f packet -o v.pkt ints 2>> obs.err
	./nexus loadInts v.pkt >> obs.txt 2>> obs.err
	./nexus -f packet -o w.pkt int49 2>> obs.err
	./nexus loadInt w.pkt >> obs.txt 2>> obs.err
	rm -f z.json n.txt q.txt v.pkt w.pkt

clean:
	rm -f *.err z.json n.txt q.txt v.pkt w.pkt nexus
	rm -rf *-build *build.tmp*
