include ../list.mk

all: setup
	echo "--- list 'golden/shapes*' ---" >> obs.txt
	$(M) list 'golden/shapes*' >> obs.txt 2>> build.err
	echo "--- list 'golden/zz*' ---" >> obs.txt
	$(M) list 'golden/zz*' > zz.out 2> zz.err; echo "exit $$?" >> obs.txt
	wc -c < zz.out | tr -d ' ' >> obs.txt
	grep -c "golden/zz" zz.err >> obs.txt
	cat zz.err >> build.err
