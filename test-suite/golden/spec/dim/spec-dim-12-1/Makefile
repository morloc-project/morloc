all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	while read -r cmd args; do \
	  echo "$$cmd $$args" >> obs.txt; \
	  ./nexus $$cmd $$args >> obs.txt 2>&1 < /dev/null; \
	done < cases.txt; true
	if morloc make -o deep deep.loc 2> deep.err; then echo UNEXPECTED >> obs.txt; else grep -o 'In .*' deep.err >> obs.txt; fi

clean:
	rm -rf nexus deep pools *.err __pycache__
	rm -rf *-build *build.tmp*
