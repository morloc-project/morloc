all:
	rm -f *.err obs.txt
	morloc dump parse -t countdown main.loc > obs.txt 2> build.err
	morloc dump types -t countdown main.loc >> obs.txt 2>> build.err
	morloc dump placement -t score main.loc >> obs.txt 2>> build.err
	morloc dump pools -t countdown main.loc 2>> build.err | sed -E 's/(^|[^A-Za-z0-9_])([mns])[0-9]+/\1\2#/g; s/#[0-9]+/#/g; s/`[A-Za-z0-9@]+//g' >> obs.txt
	if morloc dump -t nope main.loc > /dev/null 2> refuse.err; then echo "unknown term accepted" >> obs.txt; else tail -n 1 refuse.err >> obs.txt; fi

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
