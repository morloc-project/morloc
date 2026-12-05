all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus roll 2 '[1,2,3]' > obs.txt 2> obs.err
	./nexus roll 5 '[1,2,3]' >> obs.txt 2>&1 || true
	./nexus rollv 2 '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus rollv 5 '[1,2,3]' >> obs.txt 2>&1 || true
	if morloc make -o recursive recursive.loc 2> recursive.err; then echo UNEXPECTED >> obs.txt; else (grep -q "^recursive.loc:" recursive.err && grep -q "In 'f': .*the type is recursive" recursive.err && echo OK || echo MISSING) >> obs.txt; fi
	if morloc make -o header header.loc 2> header.err; then echo UNEXPECTED >> obs.txt; else (grep -q "^header.loc:" header.err && grep -q "In 'f': .*Tree (Hdr 3) cannot be checked: the type is recursive" header.err && echo OK || echo MISSING) >> obs.txt; fi
	if morloc make -o shift shift.loc 2> shift.err; then echo UNEXPECTED >> obs.txt; else (grep -q "^shift.loc:" shift.err && grep -q "In 'f': .*T Int (Vector n Int) (Vector n Int) cannot be checked" shift.err && echo OK || echo MISSING) >> obs.txt; fi
	if morloc make -o hidden hidden.loc 2> hidden.err; then echo UNEXPECTED >> obs.txt; else (grep -q "^hidden.loc:" hidden.err && grep -q "In 'f': .*the type is recursive" hidden.err && echo OK || echo MISSING) >> obs.txt; fi
	morloc make -o repeat repeat.loc 2> repeat.err
	./repeat roll 2 '[1,2,3]' >> obs.txt 2>> obs.err
	./repeat roll 5 '[1,2,3]' >> obs.txt 2>&1 || true
	./repeat rollw 2 '[1,2,3]' >> obs.txt 2>> obs.err
	./repeat rollw 5 '[1,2,3]' >> obs.txt 2>&1 || true

clean:
	rm -rf nexus recursive header shift hidden repeat pools *err __pycache__
	rm -rf *-build *build.tmp*
