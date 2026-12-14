all:
	rm -f *.err obs.txt
	rm -rf cache
	mkdir cache
	morloc make -o nexus main.loc 2> build.err
	MORLOC_CACHE_BASE=$$PWD/cache ./nexus litC >> obs.txt 2> obs.err
	MORLOC_CACHE_BASE=$$PWD/cache ./nexus litC >> obs.txt 2>> obs.err
	@echo "a_packets: $$(ls cache/a/*.dat 2>/dev/null | wc -l | tr -d ' ')" >> obs.txt
	@echo "zero_length_arrays: $$(grep -c '\[0\] =' nexus-build/pools/cpp/pool.cpp)" >> obs.txt

clean:
	rm -rf nexus nexus-build pools cache *.err
	rm -rf *-build *build.tmp*
