all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus len abc >> obs.txt 2>> obs.err
	for k in 0 7 18446744073709551615; do ./nexus same $$k >> obs.txt 2>> obs.err; done
	for k in -9223372036854775808 9223372036854775807; do ./nexus signed " $$k" >> obs.txt 2>> obs.err; done
	./nexus find '[4,5]' 5 >> obs.txt 2>> obs.err
	./nexus --keep-null find '[4,5]' 6 >> obs.txt 2>> obs.err
	./nexus lent 3 >> obs.txt 2>> obs.err
	./nexus given '[5,4]' >> obs.txt 2>> obs.err
	./nexus kept '[5,4]' >> obs.txt 2>> obs.err
	./nexus chain abc >> obs.txt 2>> obs.err
	./nexus each '["a","bcd"]' >> obs.txt 2>> obs.err
	./nexus total '[1,2,3]' >> obs.txt 2>> obs.err
	./nexus whole '{"at":18446744073709551615,"off":-1,"box":3}' >> obs.txt 2>> obs.err
	./nexus parts '{"at":7,"off":-1,"box":3}' >> obs.txt 2>> obs.err
	./nexus move '{"at":7,"off":-1,"box":3}' 9 >> obs.txt 2>> obs.err
	./nexus built 9 >> obs.txt 2>> obs.err
	./nexus plain '[3,4]' >> obs.txt 2>> obs.err
	./nexus foldSizes --n 5 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools *.err *-build *build.tmp*
