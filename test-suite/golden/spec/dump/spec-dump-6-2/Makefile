all:
	rm -f *.err obs.txt
	morloc dump placement main.loc > obs.txt 2> build.err
	morloc dump placement -t shown main.loc >> obs.txt 2>> build.err

clean:
	rm -f *.err
