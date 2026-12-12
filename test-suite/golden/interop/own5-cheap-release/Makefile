all:
	rm -f *.err obs.txt
	morloc make -o cpp main-cpp.loc 2> build.err
	morloc make -o rust main-rust.loc 2>> build.err
	for lang in cpp rust; do for f in unitRead intRead unitLet intLet unitEnd intEnd intTwice intHeld intList intShared; do \
	  echo "--- $$lang $$f ---" >> obs.txt; \
	  ./$$lang $$f 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt; \
	done; done
	echo "--- cpp release takes ---" >> obs.txt
	grep -cE "^ *(int|mlc::Unit) n[0-9]+ = mlc::take_field_release\\(std::get<" cpp-build/pools/cpp/pool.cpp >> obs.txt

clean:
	rm -rf cpp rust pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
