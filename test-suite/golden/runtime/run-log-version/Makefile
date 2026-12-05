all:
	rm -f obs.txt *.err
	morloc make -o logver main.loc 2> build.err
	./logver one 1 >> obs.txt 2> obs.err
	grep "^version=" obs.err >> obs.txt

clean:
	rm -rf logver *.err __pycache__
	rm -rf *-build *build.tmp*
