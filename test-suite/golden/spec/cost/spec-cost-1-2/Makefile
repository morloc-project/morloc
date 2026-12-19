all:
	rm -f *.err obs.txt
	morloc make -o one one.loc 2> build.err
	morloc make -o two two.loc 2> two.err
	./one bump 10 >> obs.txt
	./two bump 10 >> obs.txt
	./one scaled 10 >> obs.txt
	./one step 10 >> obs.txt
	if grep -q "warning:" build.err && grep -q "'bump'" build.err; then echo "OK: own tie warned" >> obs.txt; else echo "UNEXPECTED: own tie not warned" >> obs.txt; fi
	if grep -q "'scale'" build.err; then echo "UNEXPECTED: imported tie warned" >> obs.txt; else echo "OK: imported tie silent" >> obs.txt; fi
	if grep -q "'step'" build.err; then echo "UNEXPECTED: cheaper body warned" >> obs.txt; else echo "OK: cheaper body silent" >> obs.txt; fi

clean:
	rm -rf one two pools __pycache__ lib/__pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
