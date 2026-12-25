include ../list.mk

all: setup
	echo "--- list golden/shapes-py ---" >> obs.txt
	$(M) list golden/shapes-py >> obs.txt 2>> build.err
	echo "--- list -r golden/shapes-py ---" >> obs.txt
	$(M) list -r golden/shapes-py >> obs.txt 2>> build.err
	echo "--- list -a golden/shapes-py ---" >> obs.txt
	$(M) list -a golden/shapes-py 2>> build.err | cut -f2,3 >> obs.txt
	echo "--- list -a -r golden/shapes-py ---" >> obs.txt
	$(M) list -a -r golden/shapes-py 2>> build.err | cut -f2,3 >> obs.txt
