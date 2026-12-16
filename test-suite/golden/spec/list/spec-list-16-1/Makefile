include ../list.mk

all: setup
	$(M) list --json golden/shapes 2>> build.err | python3 ../json-fields.py >> obs.txt
	$(M) list --json golden/shapes measure 2>> build.err | python3 ../json-fields.py >> obs.txt
