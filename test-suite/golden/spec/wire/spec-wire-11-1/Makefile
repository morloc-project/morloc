all:
	rm -f *.err obs.txt saved.json
	morloc make -o nexus main.loc 2> build.err
	./nexus loadBlob blob.json > obs.txt 2>> obs.err
	./nexus echoBlob blob.json >> obs.txt 2>> obs.err
	./nexus echoBlob '{"name":"c","bytes":"-_8"}' >> obs.txt 2>> obs.err
	./nexus saveLoadBlob saved.json >> obs.txt 2>> obs.err
	python3 -c 'print(open("saved.json").read())' >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err saved.json
	rm -rf *-build *build.tmp*
