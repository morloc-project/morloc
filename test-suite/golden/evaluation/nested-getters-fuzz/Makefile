EMIT = 1 2 3 4 5 6 7 8 9 10 11 12
RUN = 13

all:
	rm -rf *.err obs.txt work
	for l in cpp rust; do \
	  for s in $(EMIT); do \
	    python3 gen.py $$s $$l work/$$l-$$s; \
	    (cd work/$$l-$$s && MORLOC_TEST_EMIT_ONLY=1 morloc make -o n p.loc) > /dev/null 2>> build.err \
	      && echo "$$l $$s emitted" >> obs.txt || echo "$$l $$s refused" >> obs.txt; \
	  done; \
	  python3 gen.py $(RUN) $$l work/$$l-$(RUN); \
	  (cd work/$$l-$(RUN) && morloc make -o n p.loc) 2>> build.err; \
	  echo "$$l $(RUN) $$(python3 check.py work/$$l-$(RUN)/n work/$$l-$(RUN)/exp.json 2>> obs.err)" >> obs.txt; \
	done

clean:
	rm -rf work __pycache__ *.err
	rm -rf *-build *build.tmp*
