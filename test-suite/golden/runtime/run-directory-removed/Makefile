all:
	rm -f *.err obs.txt
	morloc make -o main main.loc 2> build.err
	bash check.sh > obs.txt 2> obs.err

clean:
	rm -rf main main.manifest pools __pycache__ obs.err build.err out.json
	rm -rf *-build *build.tmp*
