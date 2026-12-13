all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- comp ---" >> obs.txt
	./nexus comp T >> obs.txt 2>> obs.err
	./nexus comp C >> obs.txt 2>> obs.err
	echo "--- flipCpp ---" >> obs.txt
	./nexus flipCpp T >> obs.txt 2>> obs.err
	./nexus flipCpp F >> obs.txt 2>> obs.err
	echo "--- flagR ---" >> obs.txt
	./nexus flagR T >> obs.txt 2>> obs.err
	./nexus flagR Off >> obs.txt 2>> obs.err
	echo "--- dotPy ---" >> obs.txt
	./nexus dotPy >> obs.txt 2>> obs.err
	echo "--- crossRust ---" >> obs.txt
	./nexus crossRust 7 >> obs.txt 2>> obs.err
	echo "--- both ---" >> obs.txt
	./nexus both G >> obs.txt 2>> obs.err
	echo "--- qualified ---" >> obs.txt
	./nexus qualified >> obs.txt 2>> obs.err
	echo "--- firstOf ---" >> obs.txt
	./nexus firstOf '[{"Cross":[3]},"Dot"]' >> obs.txt 2>> obs.err
	./nexus firstOf '["Dot",{"Cross":[3]}]' >> obs.txt 2>> obs.err
	echo "--- tagged ---" >> obs.txt
	./nexus tagged 4 >> obs.txt 2>> obs.err
	echo "--- Cross ---" >> obs.txt
	./nexus Cross 5 >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
