all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- dnaPy ---" >> obs.txt
	./nexus dnaPy GATTACAN >> obs.txt 2>> obs.err
	echo "--- codes ---" >> obs.txt
	./nexus codes TAGCN >> obs.txt 2>> obs.err
	echo "--- levelCpp ---" >> obs.txt
	./nexus levelCpp '["High","Extreme","Low"]' >> obs.txt 2>> obs.err
	echo "--- levelTags ---" >> obs.txt
	./nexus levelTags '["Extreme","Low","Mid","High"]' >> obs.txt 2>> obs.err
	echo "--- purineR ---" >> obs.txt
	./nexus purineR GAAG >> obs.txt 2>> obs.err
	./nexus purineR GAT >> obs.txt 2>> obs.err || echo "purineR GAT refused" >> obs.txt
	echo "--- exprRust ---" >> obs.txt
	./nexus exprRust 5 >> obs.txt 2>> obs.err
	echo "--- resultPy ---" >> obs.txt
	./nexus resultPy 3 >> obs.txt 2>> obs.err
	echo "--- sumExpr ---" >> obs.txt
	./nexus sumExpr '{"Add":[{"Neg":[{"Lit":[5]}]},{"Lit":[2]}]}' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err *.manifest
	rm -rf *-build *build.tmp*
