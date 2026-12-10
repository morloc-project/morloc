all:
	rm -f *.err obs.txt
	morloc make -o nexus-cpp main-cpp.loc 2>> build.err
	CXX="$${CXX:-g++} -fsanitize=address,undefined -fno-sanitize-recover=all" morloc make -o asan-cpp main-cpp.loc 2>> build.err
	morloc make -o nexus-rs main-rs.loc 2>> build.err
	for l in cpp rs; do for f in condTwin loopTwin loopAgain strTwin papTwin condMove loopMove strMove keepMove condKeep papMap unread condUnread; do echo "$$l $$f $$(./nexus-$$l $$f 1 2>> obs.err || echo failed)" >> obs.txt; done; done
	for f in condTwin loopTwin loopAgain strTwin papTwin condMove loopMove strMove keepMove condKeep papMap unread condUnread; do echo "asan $$f $$(ASAN_OPTIONS=detect_leaks=0 ./asan-cpp $$f 1 2>> obs.err || echo failed)" >> obs.txt; done

clean:
	rm -rf nexus-* asan-* pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
