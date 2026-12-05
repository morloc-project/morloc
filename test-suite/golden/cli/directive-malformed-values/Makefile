all:
	rm -f *.err obs.txt
	morloc make -o ok ok.loc 2> build.err
	./ok f --xs 1 --xs 2 > obs.txt 2> obs.err
	if morloc make -o nodash nodash.loc 2> nodash.err; then echo UNEXPECTED >> obs.txt; else grep -c 'nodash.loc:.*`@arg max-count`' nodash.err >> obs.txt; fi
	if morloc make -o spaced spaced.loc 2> spaced.err; then echo UNEXPECTED >> obs.txt; else grep -c '`@arg -m --max-count`' spaced.err >> obs.txt; fi
	if morloc make -o bare bare.loc 2> bare.err; then echo UNEXPECTED >> obs.txt; else grep -c '`@arg --`' bare.err >> obs.txt; fi
	if morloc make -o shorts shorts.loc 2> shorts.err; then echo UNEXPECTED >> obs.txt; else grep -c '`@true -ab`' shorts.err >> obs.txt; fi
	if morloc make -o manyyes manyyes.loc 2> manyyes.err; then echo UNEXPECTED >> obs.txt; else grep -c '`@many yes`' manyyes.err >> obs.txt; fi
	if morloc make -o unsigned unsigned.loc 2> unsigned.err; then echo UNEXPECTED >> obs.txt; else grep -c 'unsigned.loc:.*`@mime`' unsigned.err >> obs.txt; fi
	if morloc make -o fieldparse fieldparse.loc 2> fieldparse.err; then echo UNEXPECTED >> obs.txt; else grep -c 'fieldparse.loc:.*not allowed on a record field' fieldparse.err >> obs.txt; fi

clean:
	rm -rf ok fieldparse nodash spaced bare shorts manyyes unsigned __pycache__ *.err
	rm -rf *-build *build.tmp*
