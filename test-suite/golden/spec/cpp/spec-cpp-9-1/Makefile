# Messages are compared without their trace lines.
all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	morloc make --unsafe-skip-enum-check -o nexus-skip main.loc 2>> build.err
	morloc make --unsafe-skip-enum-check --debug -o nexus-debug main.loc 2>> build.err
	for f in scalar listed recorded boxed optional called; do \
	  for x in 2 7; do \
	    echo "default $$f $$x" >> obs.txt; \
	    ./nexus $$f $$x >> obs.txt 2> run.err || grep -v "^ *at \|^Error: run failed\|^$$" run.err >> obs.txt; \
	  done; \
	done
	for f in scalar called boxed; do \
	  echo "unchecked $$f 7" >> obs.txt; \
	  ./nexus-skip $$f 7 >> obs.txt 2> run.err || grep -v "^ *at \|^Error: run failed\|^$$" run.err >> obs.txt; \
	  echo "debug $$f 7" >> obs.txt; \
	  ./nexus-debug $$f 7 >> obs.txt 2> run.err || grep -v "^ *at \|^Error: run failed\|^$$" run.err | head -1 >> obs.txt; \
	done
	echo "default tested last clauses: $$(grep -c "no clause matched" nexus-build/pools/cpp/pool.cpp)" >> obs.txt
	echo "unchecked tested last clauses: $$(grep -c "no clause matched" nexus-skip-build/pools/cpp/pool.cpp)" >> obs.txt

clean:
	rm -rf nexus nexus-skip nexus-debug pools *.err .morloc-debug
	rm -rf *-build *build.tmp*
