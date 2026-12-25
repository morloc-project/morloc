include ../list.mk

all: setup
	cd app && $(M) make --install main.loc 2>> ../build.err
	$(M) list app >> obs.txt 2>> build.err
	$(M) list -d app >> obs.txt 2>> build.err
	$(M) list app golden/shapes 2>> build.err | awk -F': ' '{print $$1}' | uniq >> obs.txt
