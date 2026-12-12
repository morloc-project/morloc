all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus outerFirst '{"a":{"b":"bee","c":"sea"},"z":"zed"}' >> obs.txt 2>> obs.err
	./nexus innerFirst '{"a":{"b":"bee","c":"sea"},"z":"zed"}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__
	rm -f *.err
	rm -rf *-build *build.tmp*
