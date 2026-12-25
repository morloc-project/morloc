include ../list.mk

all: setup
	$(M) install --no-typecheck $(CURDIR)/ops 2>> build.err
	$(M) install --no-typecheck $(CURDIR)/ops-py 2>> build.err
	echo "--- list golden/ops:(<+) ---" >> obs.txt
	$(M) list 'golden/ops:(<+)' 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/ops:combine ---" >> obs.txt
	$(M) list golden/ops:combine 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list :combine ---" >> obs.txt
	$(M) list :combine 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
	echo "--- list golden/ops:Combine ---" >> obs.txt
	$(M) list golden/ops:Combine 2>> build.err | sed 's|$(STATE)|STATE|g' >> obs.txt
