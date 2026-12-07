all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus viaCpp 2 5 >> obs.txt 2>> obs.err
	./nexus viaPy 2 5 >> obs.txt 2>> obs.err
	./nexus probe 7 2>> obs.err | python3 -c "import json, sys; print(json.load(sys.stdin))" >> obs.txt

clean:
	rm -rf nexus pools *.err __pycache__
	rm -rf *-build *build.tmp*
