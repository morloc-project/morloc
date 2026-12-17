include ../list.mk

all: setup
	echo "--- list golden/shapes:Box ---" >> obs.txt
	$(M) list golden/shapes:Box 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/shapes:Shape ---" >> obs.txt
	$(M) list golden/shapes:Shape 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/shapes-py:Measure ---" >> obs.txt
	$(M) list golden/shapes-py:Measure 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
