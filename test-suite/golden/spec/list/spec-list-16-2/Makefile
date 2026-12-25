include ../list.mk

all: setup
	$(M) list --json 2>> build.err | python3 fields.py >> obs.txt
