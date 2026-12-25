export MORLOC_WRITE_BUFFER_BYTES = 4096

all:
	rm -f *.err obs.txt *.dat
	morloc make -o nexus main.loc 2> build.err
	for z in 0 3; do \
	  ./nexus wrReads $$z r.dat 2>> obs.err || echo "FAIL wrReads" >> obs.txt; \
	  ./nexus wpReads $$z p.dat 2>> obs.err || echo "FAIL wpReads" >> obs.txt; \
	  echo "reads $$z $$(python3 same.py r.dat p.dat)" >> obs.txt; \
	done
	./nexus run bad.dat >> obs.txt 2>> obs.err
	./nexus tally bad.dat >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *.dat
	rm -rf *-build *build.tmp*
