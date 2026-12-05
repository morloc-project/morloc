all:
	rm -f *.err obs.txt
	if morloc make -o nexus main.loc 2> build.err; then echo UNEXPECTED > obs.txt; else (grep -q 'Source path is a directory, not a file: .*pkg' build.err && echo OK || echo MISSING) > obs.txt; fi
	if morloc make -o cppnexus cpp.loc 2> cpp.err; then echo UNEXPECTED >> obs.txt; else (grep -q 'Source path is a directory, not a file: .*cpkg/x' cpp.err && echo OK || echo MISSING) >> obs.txt; fi

clean:
	rm -rf nexus cppnexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
