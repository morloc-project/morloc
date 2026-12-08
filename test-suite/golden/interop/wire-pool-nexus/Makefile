REC := '[1, [[2, []], [3, [[4, []]]]]]'
PID := '{"val": 1, "sub": {"val": 2, "sub": null}}'
TID := '{"N": [{"N": [{"L": [3]}]}]}'
MBOX := '[["a", {"Box": [1]}], ["b", {"Empty": []}]]'
VBOX := '{"VBox": [[1, 2, 3]]}'

all:
	rm -f *.err obs.txt boxes.dat
	morloc make -o nexus main.loc 2> build.err
	./nexus rec $(REC) > obs.txt 2> obs.err
	./nexus recG $(REC) >> obs.txt 2>> obs.err
	./nexus pid $(PID) >> obs.txt 2>> obs.err
	./nexus pidG $(PID) >> obs.txt 2>> obs.err
	./nexus rid $(REC) >> obs.txt 2>> obs.err
	./nexus ridG $(REC) >> obs.txt 2>> obs.err
	./nexus wid $(REC) >> obs.txt 2>> obs.err
	./nexus widG $(REC) >> obs.txt 2>> obs.err
	./nexus tid $(TID) >> obs.txt 2>> obs.err
	./nexus tidG $(TID) >> obs.txt 2>> obs.err
	./nexus mbox $(MBOX) >> obs.txt 2>> obs.err
	./nexus mboxG $(MBOX) >> obs.txt 2>> obs.err
	./nexus -f packet mkBoxes 1 > boxes.dat 2>> obs.err
	./nexus boxes boxes.dat >> obs.txt 2>> obs.err
	./nexus vbox $(VBOX) >> obs.txt 2>> obs.err
	./nexus vboxG $(VBOX) >> obs.txt 2>> obs.err

clean:
	rm -f *.err nexus boxes.dat
	rm -rf pools __pycache__ *-build *build.tmp*
