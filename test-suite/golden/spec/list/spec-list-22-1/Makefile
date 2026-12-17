include ../list.mk

all: setup
	echo "--- list golden/shapes ---" >> obs.txt
	$(M) list golden/shapes >> obs.txt 2>> build.err
	echo "--- list -d golden/shapes ---" >> obs.txt
	$(M) list -d golden/shapes >> obs.txt 2>> build.err
	echo "--- list golden/shapes golden/shapes-py ---" >> obs.txt
	$(M) list golden/shapes golden/shapes-py >> obs.txt 2>> build.err
