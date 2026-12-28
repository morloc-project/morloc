all:
	rm -f *.err obs.txt
	if CARGO_TERM_COLOR=never morloc make -o nexus main.loc > build.err 2>&1; then echo built > obs.txt; else echo refused > obs.txt; fi
	grep -o 'error.*is private' build.err | sort -u >> obs.txt

clean:
	rm -rf nexus* pools *.err *-build *build.tmp*
