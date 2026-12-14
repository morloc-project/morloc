all:
	rm -f *.err obs.txt
	morloc make -o unused unused.loc 2> build.err
	./unused inc 41 > obs.txt 2> obs.err
	morloc make -o used used.loc 2> used.err || true
	grep -c "used.loc:[0-9]*:[0-9]*: error" used.err >> obs.txt || true
	grep -c "Compiler bug" used.err >> obs.txt || true

clean:
	rm -rf unused used pools __pycache__
	rm -rf *-build *build.tmp*
