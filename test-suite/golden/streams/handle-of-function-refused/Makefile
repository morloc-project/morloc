all:
	rm -f *.err obs.txt
	for p in pool hash nexus; do \
	  if morloc make -o $$p case-$$p.loc 2> $$p.build.err; then echo "$$p UNEXPECTED" >> obs.txt; \
	  else cat $$p.build.err >> obs.err; printf '%s ' $$p >> obs.txt; grep -oE 'HOST-9|reads data' $$p.build.err | head -n 1 >> obs.txt; fi; \
	done

clean:
	rm -rf pool hash nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
