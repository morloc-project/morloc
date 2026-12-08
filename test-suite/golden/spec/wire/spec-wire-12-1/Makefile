REFUSED = if grep -q 'base64' obs.err; then echo refused >> obs.txt; else echo ACCEPTED >> obs.txt; fi

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus pyRev '"aGk="' > obs.txt 2>> obs.err
	./nexus cppRev '"aGk"' >> obs.txt 2>> obs.err
	./nexus rRev '"+/8="' >> obs.txt 2>> obs.err
	./nexus rustRev '"-_8"' >> obs.txt 2>> obs.err
	./nexus rustRev '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus cppRev '""' >> obs.txt 2>> obs.err
	./nexus pyRev urlsafe.json >> obs.txt 2>> obs.err
	./nexus defRev >> obs.txt 2>> obs.err
	./nexus defRev --bytes '"AQID"' >> obs.txt 2>> obs.err
	./nexus defByteRev >> obs.txt 2>> obs.err
	: > obs.err; ./nexus pyRev '"QR=="' >> obs.txt 2>> obs.err; $(REFUSED)
	: > obs.err; ./nexus cppRev '"+_8="' >> obs.txt 2>> obs.err; $(REFUSED)

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
