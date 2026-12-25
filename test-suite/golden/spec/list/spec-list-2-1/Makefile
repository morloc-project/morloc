include ../list.mk

all: setup
	echo "--- list -a golden/shapes ---" >> obs.txt
	$(M) list -a golden/shapes >> obs.txt 2>> build.err
	echo "--- list golden/shapes-py: sources and instances ---" >> obs.txt
	$(M) list -a golden/shapes-py 2>> build.err | awk -F'\t' '$$2 == "source" || $$2 == "instance"' >> obs.txt
	echo "--- list golden/nope ---" >> obs.txt
	$(M) list golden/nope > nope.out 2> nope.err; echo "exit $$?" >> obs.txt
	wc -c < nope.out | tr -d ' ' >> obs.txt
	grep -c "golden/nope" nope.err >> obs.txt
	cat nope.err >> build.err
