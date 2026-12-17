include ../list.mk

all: setup
	echo "--- list ---" >> obs.txt
	$(M) list 2>> build.err | sed -E 's/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z/TIME/' >> obs.txt
	echo "--- list -d ---" >> obs.txt
	$(M) list -d 2>> build.err | sed -E 's/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z/TIME/' >> obs.txt
	echo "--- fields ---" >> obs.txt
	$(M) list 2>> build.err | awk '{print NF}' | sort -u >> obs.txt
