include ../list.mk

all: setup
	echo "--- list :area ---" >> obs.txt
	$(M) list :area 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list area ---" >> obs.txt
	$(M) list area > bare.out 2>> build.err; $(M) list :area > colon.out 2>> build.err; cmp -s bare.out colon.out && echo same >> obs.txt
	echo "--- list golden/shapes-py:area ---" >> obs.txt
	$(M) list golden/shapes-py:area 2>> build.err | sed 's|$(STATE)|STATE|g' | awk '/^([^ ]|  at )/' >> obs.txt
	echo "--- list 'golden/*:scale' ---" >> obs.txt
	$(M) list 'golden/*:scale' 2>> build.err | grep -c '^scale ::' >> obs.txt
	echo "--- list :nope ---" >> obs.txt
	$(M) list :nope > nope.out 2> nope.err; echo "exit $$?" >> obs.txt
	wc -c < nope.out | tr -d ' ' >> obs.txt
	echo "--- list golden/zz:area ---" >> obs.txt
	$(M) list golden/zz:area > zz.out 2> zz.err; echo "exit $$?" >> obs.txt
	cat nope.err zz.err >> build.err
