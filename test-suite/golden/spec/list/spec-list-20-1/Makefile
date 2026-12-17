include ../list.mk

all: setup
	echo "--- list ---" >> obs.txt
	$(M) list 2>> build.err | awk '{print $$1, $$2}' >> obs.txt
	echo "--- list golden/shapes ---" >> obs.txt
	$(M) list golden/shapes 2>> build.err | awk 'NR == 1' >> obs.txt
	echo "--- list -a golden/shapes ---" >> obs.txt
	$(M) list -a golden/shapes 2>> build.err | awk 'NR == 1' >> obs.txt
	echo "--- list golden/shapes:area ---" >> obs.txt
	$(M) list golden/shapes:area 2>> build.err | awk 'NR <= 2' >> obs.txt
	echo "--- list golden/shapes:scale golden/shapes ---" >> obs.txt
	$(M) list golden/shapes:scale golden/shapes 2>> build.err | awk 'NR == 1 || /^area/' >> obs.txt
	echo "--- list -a :area ---" >> obs.txt
	$(M) list -a :area > a.out 2> a.err; echo "exit $$?" >> obs.txt
	wc -c < a.out | tr -d ' ' >> obs.txt
	cat a.err >> build.err
