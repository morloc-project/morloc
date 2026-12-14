all:
	rm -f *.err obs.txt
	morloc make -o ok ok.loc 2> build.err
	./ok f > obs.txt 2> obs.err
	./ok g >> obs.txt 2>> obs.err
	if morloc make -o exponent exponent.loc 2> exponent.err; then echo UNEXPECTED >> obs.txt; else grep -c 'is an integer written with a fraction or an exponent' exponent.err >> obs.txt; fi
	if morloc make -o fraction fraction.loc 2> fraction.err; then echo UNEXPECTED >> obs.txt; else grep -c 'is an integer written with a fraction or an exponent' fraction.err >> obs.txt; fi
	if morloc make -o nested nested.loc 2> nested.err; then echo UNEXPECTED >> obs.txt; else grep -c 'at \[1\] is an integer written' nested.err >> obs.txt; fi
	if morloc make -o duplicate duplicate.loc 2> duplicate.err; then echo UNEXPECTED >> obs.txt; else (grep -q 'key `x` more than once' duplicate.err && echo OK || echo MISSING) >> obs.txt; fi
	if morloc make -o nonintegral nonintegral.loc 2> nonintegral.err; then echo UNEXPECTED >> obs.txt; else (grep -q 'integer written' nonintegral.err && echo SPELLING || (grep -q 'Expected:' nonintegral.err && echo MISMATCH || echo MISSING)) >> obs.txt; fi

clean:
	rm -rf ok exponent fraction nested duplicate nonintegral __pycache__ *.err
	rm -rf *-build *build.tmp*
