all:
	morloc make -o nexus main.loc 2> build.err
	{ for n in 0 5; do \
	  for c in "throws $$n" "throwsUnread $$n false" "alsoReturned $$n" "twoBad $$n" \
	    "forwarded $$n" "kept $$n" "kept $$n" "keptAgain $$n" "longMessage $$n" "uncaught $$n"; do \
	    echo "$$c: $$(./nexus $$c 2>&1)"; \
	  done; done; } | sed 's/pymorloc.c:[0-9]*/pymorloc.c/; s/x\{200\}/X/g; s/X\{100\}/LONG/; s/ (mid=[0-9]*)$$//' > obs.txt 2> obs.err
