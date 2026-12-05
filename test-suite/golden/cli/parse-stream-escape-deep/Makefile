all:
	rm -f *.err obs.txt
	if morloc make -o record record.loc 2> record.err; then echo UNEXPECTED > obs.txt; else (grep -q 'cannot leave the command' record.err && echo OK || echo MISSING) > obs.txt; fi
	if morloc make -o alias alias.loc 2> alias.err; then echo UNEXPECTED >> obs.txt; else (grep -q 'cannot leave the command' alias.err && echo OK || echo MISSING) >> obs.txt; fi
	if morloc make -o literal literal.loc 2> literal.err; then echo UNEXPECTED >> obs.txt; else (grep -q 'cannot leave the command' literal.err && echo OK || echo MISSING) >> obs.txt; fi

clean:
	rm -rf record alias literal __pycache__ *.err
	rm -rf *-build *build.tmp*
