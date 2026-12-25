all:
	: > obs.txt
	rm -f *.err
	morloc make -o nexus main.loc 2> build.err
	./nexus seqCpp GATTACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqCpp GATNACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symCpp "T" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symCpp "N" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textCpp GAT >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textCpp GAx >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesCpp [65,67] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesCpp [65,0] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestCpp '["AC","T"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestCpp '["AC","TN"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqPy GATTACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqPy GATNACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symPy "T" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symPy "N" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textPy GAT >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textPy GAx >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesPy [65,67] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesPy [65,0] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestPy '["AC","T"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestPy '["AC","TN"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqR GATTACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqR GATNACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symR "T" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symR "N" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textR GAT >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textR GAx >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesR [65,67] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesR [65,0] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestR '["AC","T"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestR '["AC","TN"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqRust GATTACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqRust GATNACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symRust "T" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symRust "N" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textRust GAT >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textRust GAx >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesRust [65,67] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesRust [65,0] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestRust '["AC","T"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestRust '["AC","TN"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqNexus GATTACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus seqNexus GATNACA >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symNexus "T" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus symNexus "N" >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textNexus GAT >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus textNexus GAx >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesNexus [65,67] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus bytesNexus [65,0] >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestNexus '["AC","T"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt
	./nexus nestNexus '["AC","TN"]' >> obs.txt 2>&1 || echo "exit $$?" >> obs.txt

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
