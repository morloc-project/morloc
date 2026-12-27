all:
	rm -f *.err obs.txt
	for l in cpp rust; do \
	  MORLOC_LANG_PARAMS=rust:lto=off morloc make -o n$$l main-$$l.loc 2>> build.err; \
	  while read -r f x; do \
	    echo "$$l $$f $$(./n$$l $$f "$$x" 2>> obs.err < /dev/null || echo failed)" >> obs.txt; \
	  done < cases.txt; \
	done

clean:
	rm -rf ncpp nrust pools *.err
	rm -rf *-build *build.tmp*
