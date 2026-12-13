all:
	rm -rf *.err obs.txt w
	mkdir w && cp main.loc w/
	cd w && morloc stubs main.loc 2> ../build.err > /dev/null
	ls w | LC_ALL=C sort >> obs.txt
	cd w && morloc make -o prog main.loc 2>> ../build.err
	cd w && ./prog area '{"Circle":[1.0]}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog labelOf '{"x":1,"y":2,"label":"a"}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog scale 2.0 '{"x":1,"y":2,"label":"a"}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog twiceC '[1,2]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog twiceR '[1.0]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog shout '"a"' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog rlen '"a"' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog total '[]' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && ./prog shapeName '{"Rect":[1.0,2.0]}' 2>&1 | grep -o 'stub: .*' >> ../obs.txt
	cd w && for f in geo.hpp geo.rs geo.py geo.R; do echo "=== $$f"; morloc stubs main.loc --print $$f 2>> ../build.err; done >> ../obs.txt

clean:
	rm -rf w *.err *-build *build.tmp*
