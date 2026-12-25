all:
	rm -f *.err obs.txt
	morloc dump placement -t down main.loc > obs.txt 2> obs.err; echo "exit:$$?" >> obs.txt
	grep -c 'not found' obs.err > /dev/null && echo "source error reported" >> obs.txt
	grep -c 'no term named' obs.err > /dev/null && echo "term refused instead" >> obs.txt || true

clean:
	rm -f *.err
