all:
	rm -rf *.err obs.txt w
	mkdir w && cp main.loc keep.hpp w/
	cd w && morloc stubs main.loc --dry-run 2> ../build.err | sed "s|$$PWD/||" >> ../obs.txt
	echo "--- dry-run wrote nothing" >> obs.txt
	ls w | LC_ALL=C sort >> obs.txt
	echo "--- -o out --lang py" >> obs.txt
	cd w && morloc stubs main.loc -o out --lang py 2>> ../build.err >> ../obs.txt
	find w/out -type f | LC_ALL=C sort >> obs.txt
	echo "--- -o out again" >> obs.txt
	cd w && morloc stubs main.loc -o out 2>> ../build.err | sed "s|$$PWD/||" >> ../obs.txt
	echo "--- in place" >> obs.txt
	cd w && morloc stubs main.loc 2> ../notes.err | sed "s|$$PWD/||" >> ../obs.txt
	grep -o 'unused.py: .*' notes.err >> obs.txt
	cmp keep.hpp w/keep.hpp && echo keep.hpp unchanged >> obs.txt
	echo "--- in place again" >> obs.txt
	cd w && morloc stubs main.loc 2>> ../build.err >> ../obs.txt
	echo "--- print an existing file" >> obs.txt
	cd w && morloc stubs main.loc --print keep.hpp 2>> ../build.err | grep '^inline' >> ../obs.txt
	if (cd w && morloc stubs main.loc --print main.loc 2>> ../build.err); then echo UNEXPECTED >> obs.txt; else echo refused >> obs.txt; fi

clean:
	rm -rf w *.err *-build *build.tmp*
