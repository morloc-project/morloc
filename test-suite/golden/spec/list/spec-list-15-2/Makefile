include ../list.mk

all: setup
	echo "--- list golden/shapes:area ---" >> obs.txt
	$(M) list golden/shapes:area 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/shapes:measure ---" >> obs.txt
	$(M) list golden/shapes:measure 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/shapes:nope ---" >> obs.txt
	$(M) list golden/shapes:nope > nope.out 2> nope.err; echo "exit $$?" >> obs.txt
	wc -c < nope.out | tr -d ' ' >> obs.txt
	cat nope.err >> build.err
