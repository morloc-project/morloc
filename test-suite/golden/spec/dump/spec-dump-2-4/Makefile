STAGES = "parse" "parse --ast" "types"

all:
	rm -f *.err obs.txt
	for s in $(STAGES); do \
	  echo "stage: $$s"; \
	  morloc dump $$s main.loc 2> obs.err; echo "exit:$$?"; \
	  grep "^dump:" obs.err; \
	  grep -o "Ambiguous use of - and <+>" obs.err || echo "error missing"; \
	done > obs.txt

clean:
	rm -f *.err
