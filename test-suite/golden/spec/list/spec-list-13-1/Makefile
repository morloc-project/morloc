include ../list.mk

all: setup
	cd app && $(M) make --install main.loc 2>> ../build.err
	$(M) list -v app >> obs.txt 2>> build.err
	$(M) list 2>> build.err | cut -f1 | uniq >> obs.txt
