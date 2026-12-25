all:
	rm -rf *.err obs.txt w
	mkdir w && cp main.loc w/
	cd w && morloc stubs main.loc 2> ../build.err > /dev/null
	ls w | LC_ALL=C sort >> obs.txt
	cd w && morloc make -o prog main.loc 2>> ../build.err
	cd w && for f in gcC gcR gcP gcS; do ./prog $$f GA-T 2>&1 | grep -o 'stub: .*'; done >> ../obs.txt
	cd w && for f in a.hpp a.rs a.py a.R; do echo "=== $$f"; morloc stubs main.loc --print $$f 2>> ../build.err | grep -A$$( [ $$f = a.hpp ] && echo 6 || echo 5 ) '^[/#]* Dna: '; done >> ../obs.txt

clean:
	rm -rf w *.err *-build *build.tmp*
