all:
	rm -f obs.txt obs.err
	for p in field slice; do \
	  if morloc make -o nexus $$p.loc > build.err 2>&1; then echo "$$p: built"; else echo "$$p: refused"; grep -o "^$$p.loc:[0-9]*:[0-9]*" build.err; fi; \
	done >> obs.txt
	morloc make -o nexus main.loc 2>> obs.err
	./nexus field '{"bases":[1,2,3],"quals":[4,5,6]}' >> obs.txt 2>> obs.err
	./nexus known '[1,2,3,4,5,6,7,8,9]' >> obs.txt 2>> obs.err
	./nexus each '[[1,2,3,4],[5,6,7,8]]' >> obs.txt 2>> obs.err
	./nexus omitted '[1,2,3,4]' 2 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus* pools __pycache__ build.err
