VAL := '{"N": [{"N": [{"L": [3]}]}]}'

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus tid $(VAL) > obs.txt 2> obs.err
	./nexus tidG $(VAL) >> obs.txt 2>> obs.err

clean:
	rm -f *.err nexus
	rm -rf pools __pycache__ *-build *build.tmp*
