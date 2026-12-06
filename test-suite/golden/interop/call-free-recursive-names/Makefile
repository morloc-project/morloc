all:
	rm -f *.err
	: > obs.txt
	morloc make -o nexus main.loc 2> build.err
	python3 schemas.py >> obs.txt 2>> obs.err
	./nexus alias '{"v":1,"kids":[{"v":2,"kids":[]}]}' >> obs.txt 2>> obs.err
	./nexus newtyped '{"v":1,"kids":[{"v":2,"kids":[]}]}' >> obs.txt 2>> obs.err
	./nexus aliasOfAlias '[[],[[]]]' >> obs.txt 2>> obs.err
	./nexus aliasOfApplied '[1,[2,null]]' >> obs.txt 2>> obs.err
	./nexus nested '{"val":{"val":1,"sub":{"val":2,"sub":null}},"sub":null}' >> obs.txt 2>> obs.err
	./nexus nested '{"val":{"val":1,"sub":{"val":{"val":2,"sub":null},"sub":null}},"sub":null}' >> obs.txt 2>> obs.err; echo "ill-typed exit: $$?" >> obs.txt
	./nexus overMap '[["a",[[["b",[]]]]]]' >> obs.txt 2>> obs.err
	./nexus overWrap '[[[[]]]]' >> obs.txt 2>> obs.err

clean:
	rm -rf nexus pools __pycache__ *.err
	rm -rf *-build *build.tmp*
