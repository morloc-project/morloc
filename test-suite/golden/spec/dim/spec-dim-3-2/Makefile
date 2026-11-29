FIX = sed 's/file .[^:]*:/file:/'
RUN = 2>&1; echo "exit: $$?"

all:
	rm -f *.err obs.txt *.vs three.json
	morloc make -o nexus main.loc 2> build.err
	./nexus -f json mk 3 > three.json 2>> obs.err
	./nexus -f voidstar mk 2 > two.vs 2>> obs.err
	echo "--- shared length, json ---" > obs.txt
	./nexus same '[1,2]' '[3,4]' >> obs.txt $(RUN) >> obs.txt
	./nexus same '[1,2]' '[3]' >> obs.txt $(RUN) >> obs.txt
	echo "--- shared length, json and voidstar files ---" >> obs.txt
	./nexus dot three.json two.vs >> obs.txt $(RUN) >> obs.txt
	./nexus dot three.json '[1,1,1]' >> obs.txt $(RUN) >> obs.txt
	echo "--- label in a condition ---" >> obs.txt
	./nexus roll 2 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus roll 5 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus roll 5 three.json >> obs.txt $(RUN) >> obs.txt
	echo "--- negative label in a length ---" >> obs.txt
	./nexus rep 0 7 >> obs.txt $(RUN) >> obs.txt
	./nexus rep -1 7 >> obs.txt $(RUN) >> obs.txt
	echo "--- every element of a list ---" >> obs.txt
	./nexus pairLen '[[1,2],[[3,4],[5,6]]]' >> obs.txt $(RUN) >> obs.txt
	./nexus pairLen '[[1,2],[[3,4],[5]]]' >> obs.txt $(RUN) >> obs.txt
	./nexus pairLen '[[1,2],[]]' >> obs.txt $(RUN) >> obs.txt
	echo "--- optional ---" >> obs.txt
	./nexus firstOpt null >> obs.txt $(RUN) >> obs.txt
	./nexus firstOpt '[[1],[2,3]]' >> obs.txt $(RUN) >> obs.txt
	echo "--- unrolled record ---" >> obs.txt
	./nexus opts --left '[1,2]' --right '[3,4]' >> obs.txt $(RUN) >> obs.txt
	./nexus opts --left '[1,2]' --right '[3]' >> obs.txt $(RUN) >> obs.txt
	echo "--- records in a list ---" >> obs.txt
	./nexus deep ok.json '[5]' >> obs.txt $(RUN) >> obs.txt
	./nexus deep ragged.json '[5]' >> obs.txt $(RUN) >> obs.txt
	./nexus deep '[]' '[5,6]' >> obs.txt $(RUN) >> obs.txt
	echo "--- a length that is an expression ---" >> obs.txt
	./nexus grow '[1,2]' '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus grow '[1,2]' '[1]' >> obs.txt $(RUN) >> obs.txt
	echo "--- a label on a string ---" >> obs.txt
	./nexus named x '[1,2]' '[3,4]' >> obs.txt $(RUN) >> obs.txt
	./nexus named x '[1,2]' '[3]' >> obs.txt $(RUN) >> obs.txt
	echo "--- a table's rows ---" >> obs.txt
	./nexus rows t.csv '[5,6]' >> obs.txt $(RUN) >> obs.txt
	./nexus rows t.csv '[5]' >> obs.txt $(RUN) >> obs.txt
	./nexus three t3.csv >> obs.txt $(RUN) >> obs.txt
	./nexus three t.csv >> obs.txt $(RUN) >> obs.txt
	echo "--- a length that alone determines its variable ---" >> obs.txt
	./nexus plus1 '[1]' >> obs.txt $(RUN) >> obs.txt
	./nexus plus1 '[]' >> obs.txt $(RUN) >> obs.txt
	./nexus twice '[1,2]' >> obs.txt $(RUN) >> obs.txt
	./nexus twice '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus square '[1,2,3,4]' '[7,8]' >> obs.txt $(RUN) >> obs.txt
	./nexus square '[1,2,3]' '[7,8]' >> obs.txt $(RUN) >> obs.txt
	./nexus square '[1,2,3,4]' '[7]' >> obs.txt $(RUN) >> obs.txt
	./nexus square1 '[1,2,3,4]' >> obs.txt $(RUN) >> obs.txt
	./nexus square1 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus pair1 '[1]' '[1,2]' >> obs.txt $(RUN) >> obs.txt
	./nexus pair1 '[1]' '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus down '[1,2]' >> obs.txt $(RUN) >> obs.txt
	./nexus down '[1,2,3,4,5,6,7,8,9,10,11]' >> obs.txt $(RUN) >> obs.txt
	echo "--- an export without a signature ---" >> obs.txt
	./nexus unsigned '[1,2]' '[3,4]' >> obs.txt $(RUN) >> obs.txt
	./nexus unsigned '[1,2]' '[3]' >> obs.txt $(RUN) >> obs.txt
	echo "--- a relation the body needs, stated in the signature ---" >> obs.txt
	./nexus stated 2 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus stated 4 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt
	./nexus stated 5 '[1,2,3]' >> obs.txt $(RUN) >> obs.txt

clean:
	rm -rf nexus pools *err __pycache__ three.json *.vs
	rm -rf *-build *build.tmp*
