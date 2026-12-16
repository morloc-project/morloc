all:
	rm -f *.err obs.txt
	morloc dump parse --ast -t countdown main.loc 2> build.err | sed -E 's/(^|[^A-Za-z0-9_])([mns])[0-9]+/\1\2#/g; s/#[0-9]+/#/g; s/`[A-Za-z0-9@]+//g' > obs.txt
	morloc dump types --ast -t countdown main.loc 2>> build.err | sed -E 's/(^|[^A-Za-z0-9_])([mns])[0-9]+/\1\2#/g; s/#[0-9]+/#/g; s/`[A-Za-z0-9@]+//g' >> obs.txt
	morloc dump pools --ast -t countdown main.loc 2>> build.err | sed -E 's/(^|[^A-Za-z0-9_])([mns])[0-9]+/\1\2#/g; s/#[0-9]+/#/g; s/`[A-Za-z0-9@]+//g' >> obs.txt

clean:
	rm -rf nexus nexus-build pools __pycache__ *-build *build.tmp*
	rm -f *.err *.txt.tmp a.out b.out c.out d.out dump.out
