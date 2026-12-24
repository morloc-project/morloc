all:
	for l in cpp rust; do morloc make -o n$$l main-$$l.loc; done 2> build.err
	for l in cpp rust; do for n in 0 4 5 12; do ./n$$l pair $$n; done; done > obs.txt 2> obs.err
