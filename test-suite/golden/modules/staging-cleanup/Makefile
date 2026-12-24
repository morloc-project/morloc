all:
	rm -rf obs.txt *.err q-build r-build *build.tmp*
	mkdir -p q-build && touch q-build/mine
	morloc make -o q main.loc 2> refused.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "Refusing to overwrite" refused.err && echo REFUSED) >> obs.txt
	ls -d q-build.tmp.* 2>/dev/null | wc -l | tr -d ' ' >> obs.txt
	mkdir -p r-build.tmp.1 && touch r-build.tmp.1/.morloc-build r-build.tmp.1.lock
	morloc make -o r main.loc 2>> build.err
	./r add 1 2 >> obs.txt 2>> obs.err
	ls -d r-build.tmp.* 2>/dev/null | wc -l | tr -d ' ' >> obs.txt

clean:
	rm -rf q r *.err q-build r-build
	rm -rf *-build *build.tmp*
