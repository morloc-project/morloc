all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus bday 30 Weena > obs.txt 2>> obs.err
	./nexus rec rec-ok.json >> obs.txt 2>> obs.err
	sh check.sh >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
