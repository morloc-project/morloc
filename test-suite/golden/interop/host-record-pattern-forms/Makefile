all:
	rm -f *.err obs.txt
	if morloc make -o cpp-grouped cpp-grouped.loc 2> cpp-grouped.err; then echo "cpp-grouped UNEXPECTED_SUCCESS" >> obs.txt; elif grep -q "not supported" cpp-grouped.err; then echo "cpp-grouped refused" >> obs.txt; else echo "cpp-grouped WRONG_ERROR" >> obs.txt; fi
	if morloc make -o cpp-setter cpp-setter.loc 2> cpp-setter.err; then echo "cpp-setter UNEXPECTED_SUCCESS" >> obs.txt; elif grep -q "not supported" cpp-setter.err; then echo "cpp-setter refused" >> obs.txt; else echo "cpp-setter WRONG_ERROR" >> obs.txt; fi
	morloc make -o cpp-single cpp-single.loc 2>> build.err
	./cpp-single single $$PWD/cnt >> obs.txt 2>> obs.err
	morloc make -o cpp-plain-group cpp-plain-group.loc 2>> build.err
	./cpp-plain-group plainGroup $$PWD/cnt >> obs.txt 2>> obs.err
	if morloc make -o rust-grouped rust-grouped.loc 2> rust-grouped.err; then echo "rust-grouped UNEXPECTED_SUCCESS" >> obs.txt; elif grep -q "not supported" rust-grouped.err; then echo "rust-grouped refused" >> obs.txt; else echo "rust-grouped WRONG_ERROR" >> obs.txt; fi
	if morloc make -o rust-setter rust-setter.loc 2> rust-setter.err; then echo "rust-setter UNEXPECTED_SUCCESS" >> obs.txt; elif grep -q "not supported" rust-setter.err; then echo "rust-setter refused" >> obs.txt; else echo "rust-setter WRONG_ERROR" >> obs.txt; fi
	morloc make -o rust-single rust-single.loc 2>> build.err
	./rust-single single $$PWD/cnt >> obs.txt 2>> obs.err

clean:
	rm -rf cpp-grouped cpp-setter cpp-single cpp-plain-group rust-grouped rust-setter rust-single *.err cnt
	rm -rf *-build *build.tmp*
