all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	printf 'GATTACA\n' | ./nexus count >> obs.txt 2>> obs.err
	printf 'GAT' | ./nexus count - >> obs.txt 2>> obs.err
	printf 'GA' > bases.txt; ./nexus count bases.txt >> obs.txt 2>> obs.err
	./nexus count GATTACA > /dev/null 2>> obs.err || echo "a token is a path" >> obs.txt
	printf 'GXT' | ./nexus count > /dev/null 2>> obs.err || echo "a non-member refused" >> obs.txt
	morloc make -o bad notStr.loc 2> bad.err && echo UNEXPECTED >> obs.txt || grep -o "only for a .Str. or an alphabet sequence" bad.err >> obs.txt
	morloc make -o bad inline.loc 2> bad.err && echo UNEXPECTED >> obs.txt || grep -o "never inline" bad.err >> obs.txt

clean:
	rm -rf nexus bad pools __pycache__ *.err bases.txt
	rm -rf *-build *build.tmp*
