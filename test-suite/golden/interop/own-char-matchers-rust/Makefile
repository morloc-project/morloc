all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	echo "--- listFresh ---" >> obs.txt
	./nexus listFresh 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- holdParam ---" >> obs.txt
	./nexus holdParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- holdFresh ---" >> obs.txt
	./nexus holdFresh 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- holdPair ---" >> obs.txt
	./nexus holdPair 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- getLet ---" >> obs.txt
	./nexus getLet 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- getParam ---" >> obs.txt
	./nexus getParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- getParamOnce ---" >> obs.txt
	./nexus getParamOnce 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- nestParam ---" >> obs.txt
	./nexus nestParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- nestTwice ---" >> obs.txt
	./nexus nestTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- nestFresh ---" >> obs.txt
	./nexus nestFresh 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- nestFreshTwice ---" >> obs.txt
	./nexus nestFreshTwice 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- nestInner ---" >> obs.txt
	./nexus nestInner 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- doLocal ---" >> obs.txt
	./nexus doLocal 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- doParam ---" >> obs.txt
	./nexus doParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- doLambda ---" >> obs.txt
	./nexus doLambda 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dRec ---" >> obs.txt
	./nexus dRec 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dList ---" >> obs.txt
	./nexus dList 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dRes ---" >> obs.txt
	./nexus dRes 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dParamRes ---" >> obs.txt
	./nexus dParamRes 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dHold ---" >> obs.txt
	./nexus dHold 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dNest ---" >> obs.txt
	./nexus dNest 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dBracket ---" >> obs.txt
	./nexus dBracket 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dTuple ---" >> obs.txt
	./nexus dTuple 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt
	echo "--- dListParam ---" >> obs.txt
	./nexus dListParam 3 >> obs.txt 2>> obs.err || echo "failed" >> obs.txt

clean:
	rm -rf nexus pools __pycache__
	rm -rf *-build *build.tmp*
	rm -f *.err
