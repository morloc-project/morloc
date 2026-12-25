include ../list.mk

H := _MORLOC_ENV=golden _MORLOC_ENV_CONTRACT=1 _MORLOC_BUILD_HOOK=$(CURDIR)/hook.sh HOOK_DIR=$(CURDIR)
CLEAN := sed -E -e 's/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z/TIME/' -e 's|$(CURDIR)|<dir>|'

all: setup
	echo "--- list --registered ---" >> obs.txt
	env $(H) $(M) list --registered 2>> build.err | $(CLEAN) >> obs.txt
	echo "--- list --registered -d ---" >> obs.txt
	env $(H) $(M) list --registered -d 2>> build.err | $(CLEAN) >> obs.txt
	echo "--- list --registered --json ---" >> obs.txt
	env $(H) $(M) list --registered --json 2>> build.err | python3 -c 'import json,sys; print(sorted((o["name"], o["kind"]) for o in json.load(sys.stdin) if o["kind"] == "registered"))' >> obs.txt
	echo "--- refused ---" >> obs.txt
	env -u _MORLOC_ENV $(M) list --registered 2> outside.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "not a morloc environment" outside.err && echo REFUSED) >> obs.txt
	env $(H) $(M) list --registered -a 2> all.err && echo UNEXPECTED_SUCCESS >> obs.txt || (grep -q "takes no names and no -a" all.err && echo REFUSED) >> obs.txt
