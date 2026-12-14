all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc > /dev/null 2> build.err
	echo foo > obs.txt 2> obs.err
	./nexus foo --alg-config=algconf.json [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo --alg-config=algconf.json -m 0 -n 0 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -m 0 -n 0 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -m 5 -n 0 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -m 5 -n 2 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -n 2 -m 5 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -m 5 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo --alg-config='{"m":100,"n":1000}' [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo --alg-config=algconf-partial.json [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo -m -5 -n -3 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo [-1,-2,-3] 2>> obs.err  >> obs.txt
	./nexus foo --nosy=-7 [1,2,3] 2>> obs.err  >> obs.txt
	echo bar 2>> obs.err  >> obs.txt
	./nexus bar [1,2,3] 2>> obs.err  >> obs.txt
	./nexus bar -y a [1,2,3] 2>> obs.err  >> obs.txt
	./nexus bar -y a -t 5 -m 6 [1,2,3] 2>> obs.err  >> obs.txt
	./nexus bar -y f -t 5 -m 6 --alg-config=algconf.json [1,2,3] 2>> obs.err  >> obs.txt
	echo travelTime 2>> obs.err  >> obs.txt
	./nexus travelTime -w 2 3 4 2>> obs.err  >> obs.txt
	./nexus travelTime --add-five --nothin 10 -w 2 3 4 2>> obs.err  >> obs.txt
	echo baz 2>> obs.err  >> obs.txt
	./nexus baz foo 2>> obs.err  >> obs.txt
	./nexus baz "foo bar" 2>> obs.err  >> obs.txt
	echo bif 2>> obs.err  >> obs.txt
	./nexus bif 2>> obs.err  >> obs.txt
	./nexus bif --clean 2>> obs.err  >> obs.txt
	./nexus bif --sys-config sysconf.json --clean 2>> obs.err  >> obs.txt
	./nexus bif --sys-config sysconf.json 2>> obs.err  >> obs.txt
	./nexus bif --sys-config sysconf.json --no-clean 2>> obs.err  >> obs.txt
	echo error_paths >> obs.txt 2>> obs.err
	./nexus foo --alg-config='{}' [1,2,3] 2>> obs.err  >> obs.txt
	./nexus foo --alg-config=does-not-exist.json [1,2,3] 2>&1 | grep -c "not found" >> obs.txt || true
	./nexus foo -m foo [1,2,3] 2>&1 | grep -c -- "-m is not a valid Int" >> obs.txt || true
	./nexus foo --alg-config='{"x":1}' [1,2,3] 2>&1 | grep -c "'x' is not a field" >> obs.txt || true
	./nexus foo --alg-config='{"m":1}' -n notanint [1,2,3] 2>&1 | grep -c -- "--nosy is not a valid Int" >> obs.txt || true
	printf '{"m":100,"n":1000}' | ./nexus foo --alg-config=- - 2>&1 | grep -c "stdin" >> obs.txt || true

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
