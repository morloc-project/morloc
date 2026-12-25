include ../list.mk

all: setup
	echo "--- modules in a full listing ---" >> obs.txt
	$(M) list -a 2>> build.err | cut -f1 | uniq >> obs.txt
	echo "--- fields per line ---" >> obs.txt
	$(M) list -a 2>> build.err | awk -F'\t' '{print NF}' | sort -u >> obs.txt
	echo "--- fields per line with -d ---" >> obs.txt
	$(M) list -a -d 2>> build.err | awk -F'\t' '{print NF}' | sort -u >> obs.txt
	echo "--- descriptions ---" >> obs.txt
	$(M) list -a -d golden/shapes 2>> build.err | cut -f3,5 >> obs.txt
