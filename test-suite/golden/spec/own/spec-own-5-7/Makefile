all:
	rm -f *.err obs.txt
	morloc make -o nexus-cpp main-cpp.loc 2>> build.err
	morloc make -o nexus-rs main-rs.loc 2>> build.err
	CXX="$${CXX:-g++} -fsanitize=address" morloc make -o asan-cpp main-cpp.loc 2>> build.err
	for p in nexus-cpp nexus-rs asan-cpp; do \
	  echo "$$p $$(ASAN_OPTIONS=detect_leaks=0 ./$$p merge 5 2>> obs.err || echo failed)" >> obs.txt; \
	  echo "$$p $$(ASAN_OPTIONS=detect_leaks=0 ./$$p walk 1 '[2,3,4]' 2>> obs.err || echo failed)" >> obs.txt; \
	  echo "$$p $$(ASAN_OPTIONS=detect_leaks=0 ./$$p stored $$p.dat '[3,1,4]' 2>> obs.err || echo failed)" >> obs.txt; \
	done

clean:
	rm -rf nexus-* asan-* pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
