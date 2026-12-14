# A Packable type inside a `data` arm is listed under Wire Forms, as it is
# inside a record field.

all:
	rm -f *.err obs.txt
	morloc make -o nexus main.loc 2> build.err
	./nexus inData -hhh 2>> obs.err | sed -n '/^Return/,$$p' > obs.txt
	./nexus inRecord -hhh 2>> obs.err | sed -n '/^Return/,$$p' >> obs.txt

clean:
	rm -rf nexus pools log __pycache__ *.err
	rm -rf *-build *build.tmp*
