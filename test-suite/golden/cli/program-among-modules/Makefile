all:
	rm -f *.err obs.txt
	for f in first plain last; do morloc make -o nexus $$f.loc 2>> build.err && echo "== $$f" >> obs.txt && ./nexus -hh 2>> obs.err | grep -E "Describes|epilogue|command|operations|Not a group|^  (foo|bar|math|wrong)" | grep -v nexus >> obs.txt; done
	./nexus math h >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools
	rm -rf *-build *build.tmp*
