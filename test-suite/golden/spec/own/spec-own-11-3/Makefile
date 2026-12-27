all:
	rm -f *.err obs.txt
	for l in cpp rust; do \
	  morloc make -o n$$l main-$$l.loc 2>> build.err; \
	  for f in readTwo readBeside readPast readNamed keepOne keepAll; do \
	    echo "$$l $$f $$(./n$$l $$f 3 2>> obs.err || echo failed)" >> obs.txt; \
	  done; \
	done

clean:
	rm -rf ncpp nrust pools *.err
	rm -rf *-build *build.tmp*
