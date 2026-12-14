all:
	rm -rf *.err logs nexus obs.txt
	morloc make --debug -o nexus main.loc 2> build.err
	./nexus --log-dir logs --debug-cache-depth 10 @ f '[1,2,3]' > /dev/null 2> obs.run.err || echo "failed" >> obs.txt
	grep -o 'arg\[0\] :: aj -> [^ ]*inputs/[0-9a-f]*\.pkt' logs/*/summary.json | wc -l | tr -d ' ' >> obs.txt
	grep -o 'inputs/[0-9a-f]*\.pkt' logs/*/summary.json | sort -u | wc -l | tr -d ' ' >> obs.txt
	ls logs/*/debug/inputs/*.pkt | wc -l | tr -d ' ' >> obs.txt
	cat obs.*.err > obs.err

clean:
	rm -rf nexus pools logs obs.*.err build.err __pycache__
	rm -rf *-build *build.tmp*
