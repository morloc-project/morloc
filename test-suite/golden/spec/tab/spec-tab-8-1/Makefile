all:
	: > obs.txt
	: > obs.err
	morloc make -o nexus main.loc 2> build.err
	(./nexus same t.csv; ./nexus -f csv same t.csv; ./nexus -f jsonl same t.csv; ./nexus --print same t.csv) >> obs.txt 2>> obs.err
	(./nexus same '[]'; ./nexus same '{"x":[],"s":[]}'; ./nexus -f csv same '[]'; ./nexus slice '[]') >> obs.txt 2>> obs.err
	-if ./nexus same '[{"x":1}]' >> obs.txt 2>> obs.err; then echo UNEXPECTED; else echo OK; fi >> obs.txt
	(./nexus viaLet t.csv; ./nexus pick true t.csv u.csv; ./nexus pick false t.csv u.csv; ./nexus orThrow true t.csv) >> obs.txt 2>> obs.err
	-if ./nexus orThrow false t.csv >> obs.txt 2>> obs.err; then echo UNEXPECTED; else echo OK; fi >> obs.txt
	(for c in slice chunks parts; do ./nexus $$c t.csv; done; ./nexus slice t.csv | ./nexus slice -) >> obs.txt 2>> obs.err
	(./nexus nulls 0; ./nexus nulls 2) >> obs.txt 2>> obs.err
