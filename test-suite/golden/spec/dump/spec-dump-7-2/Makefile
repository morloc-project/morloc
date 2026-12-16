all:
	rm -f *.err obs.txt dump.out
	morloc dump pools main.loc > dump.out 2> build.err
	morloc make -o nexus main.loc 2>> build.err
	missing=0; for v in $$(awk '/^pool cpp/{f=1;next} /^pool /{f=0} f' dump.out | grep -oE '(^|[^A-Za-z0-9_])[mns][0-9]+' | grep -oE '[mns][0-9]+' | sort -u); do grep -qE "(^|[^A-Za-z0-9_])$$v([^0-9]|$$)" nexus-build/pools/cpp/pool.cpp || missing=$$((missing + 1)); done; echo "cpp names missing from pool.cpp: $$missing" > obs.txt
	missing=0; for v in $$(awk '/^pool py/{f=1;next} /^pool /{f=0} f' dump.out | grep -oE '(^|[^A-Za-z0-9_])[mns][0-9]+' | grep -oE '[mns][0-9]+' | sort -u); do case $$v in m*) w=__mm_$${v#m};; *) w=__mm_$$v;; esac; grep -qE "$$w([^0-9]|$$)" nexus-build/pools/py/pool.py || missing=$$((missing + 1)); done; echo "py names missing from pool.py: $$missing" >> obs.txt
	./nexus countdown 3 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
