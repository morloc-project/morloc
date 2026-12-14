C = '{"Link":[1,{"Link":[2,"End"]}]}'

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus unwrapKept $(C) >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus unwrapParam $(C) >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	./nexus unwrapBuild $(C) >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
