all:
	rm -f *.err obs.txt
	morloc make -o cpp main-cpp.loc 2> build.err
	morloc make -o rust main-rust.loc 2>> build.err
	for lang in cpp rust; do for f in setLoop setLoopFn setLoopRead; do \
	  echo "--- $$lang $$f ---" >> obs.txt; \
	  ./$$lang $$f 100 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt; \
	done; done

clean:
	rm -rf cpp rust pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
