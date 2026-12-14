all:
	rm -rf *.err obs.txt w
	mkdir w && cp main.loc w/
	cd w && morloc stubs main.loc 2> ../build.err > /dev/null
	ls w | LC_ALL=C sort >> obs.txt
	cd w && morloc make -o prog main.loc 2>> ../build.err
	cd w && ./prog doubleAll '[1,2]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog doubleAllR '[1.0]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog showU 3 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog showI 3 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog adder 1 2 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog depth '{"v":1,"next":null}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog baseName '"A"' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog pyShape '{"Circle":[1.0]}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog pyRec '{"name":"a","size":1}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog pairUp '[1,null]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog showA 1 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog showB 1.0 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog useR 1 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog useC 1 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog curried 1 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog nsTwice 1 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && for f in cls.rs gen.hpp gen.rs shapes.py s.hpp f.rs f.hpp; do echo "=== $$f"; morloc stubs main.loc --print $$f 2>> ../build.err; done >> ../obs.txt

clean:
	rm -rf w *.err *-build *build.tmp*
