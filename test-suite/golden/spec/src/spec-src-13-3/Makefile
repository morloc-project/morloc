all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	python3 -c 'print([1] * 300000)' > xs.json
	./nexus bytes xs.json > obs.txt 2> obs.err
	./nexus generic xs.json >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools xs.json *.err *-build *build.tmp*
