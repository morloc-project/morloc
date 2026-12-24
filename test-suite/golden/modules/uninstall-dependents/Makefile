include ../../spec/list/list.mk

all: setup
	$(M) uninstall golden/shapes 2> refused.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "golden/shapes-py" refused.err && echo REFUSED) >> obs.txt
	$(M) list 2>> build.err | awk '{print $$1}' >> obs.txt
	$(M) uninstall --recursive golden/shapes 2>> build.err && echo removed >> obs.txt
	$(M) list 2>> build.err | awk '{print $$1}' | wc -l | tr -d ' ' >> obs.txt
