INPUT := '[1,2,3.5]'

all:
	rm -f *.err obs.txt
	rm -rf cache
	mkdir cache
	printf 'version_one\n' > pkg/test/extra.txt
	cd pkg/test && morloc make -o nexus main.loc 2>> ../../build.err
	MORLOC_CACHE_BASE=$$PWD/cache pkg/test/nexus fooP $(INPUT) >> obs.txt 2>> obs.err
	printf 'version_two\n' > pkg/test/extra.txt
	cd pkg/test && morloc make -o nexus main.loc 2>> ../../build.err
	MORLOC_CACHE_BASE=$$PWD/cache pkg/test/nexus fooP $(INPUT) >> obs.txt 2>> obs.err
	printf 'version_one\n' > pkg/test/extra.txt
	echo "a_packets: $$(ls cache/a/*.dat 2>/dev/null | wc -l | tr -d ' ')" >> obs.txt

clean:
	rm -rf cache *.err pkg/test/nexus pkg/test/__pycache__ pkg/test/*-build pkg/test/*build.tmp*
	rm -rf *-build *build.tmp*
