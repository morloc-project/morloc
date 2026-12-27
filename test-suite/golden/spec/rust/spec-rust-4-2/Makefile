all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus pick 2 > obs.txt 2> obs.err
	./nexus blues '[0,2,1,2]' >> obs.txt 2>> obs.err
	./nexus name 1 >> obs.txt 2>> obs.err
	for x in numbered wide owned extra; do \
	  if morloc make -o $$x $$x.loc 2> build-$$x.err; then echo "UNEXPECTED $$x built" >> obs.txt; \
	  else grep -o 'must number `[A-Za-z]*` as [0-9]*\|must be `Copy`\|pattern `[^`]*` not covered' build-$$x.err | sort -u | sed "s/^/$$x: /" >> obs.txt; fi; \
	done

clean:
	rm -rf nexus numbered wide owned extra pools *err *-build *build.tmp*
