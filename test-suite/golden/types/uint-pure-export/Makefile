all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus idU 5 >> obs.txt 2>> obs.err
	./nexus k >> obs.txt 2>> obs.err
	./nexus idUs "[1,2,18446744073709551615]" >> obs.txt 2>> obs.err
	./nexus idU -- -1 >> obs.txt 2>> obs.err || echo "REJECTED" >> obs.txt

clean:
	rm -rf nexus pools *err __pycache__
	rm -rf *-build *build.tmp*
