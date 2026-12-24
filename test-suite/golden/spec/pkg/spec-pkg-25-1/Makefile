SANDBOX := $(CURDIR)/sandbox
REPO := $(SANDBOX)/remote/pinlib/dep
ENV := env -u _MORLOC_ENV MORLOC_HOME=$(SANDBOX)/home MORLOC_STATE=$(SANDBOX)/state \
  GIT_CONFIG_COUNT=2 \
  GIT_CONFIG_KEY_0=protocol.file.allow GIT_CONFIG_VALUE_0=always \
  GIT_CONFIG_KEY_1=url.file://$(SANDBOX)/remote/.insteadOf GIT_CONFIG_VALUE_1=https://github.com/
GIT := git -C $(REPO) -c user.name=t -c user.email=t@t

# what an install prints, with its directories and commits masked
install = (cd $(SANDBOX) && $(ENV) morloc install --no-typecheck $(1)) 2>&1 \
  | sed -E 's|$(SANDBOX)|DIR|g; s/[0-9a-f]{40}/HASH/g; s/[0-9a-f]{8}/HASH8/g' >> obs.txt

all:
	rm -rf obs.txt *.err sandbox
	mkdir -p sandbox/remote/pinlib
	cp -r dep sandbox/remote/pinlib/dep
	cp -r dep top sandbox/
	$(GIT) init -q
	$(GIT) add .
	$(GIT) commit -q -m dep
	sed "s/@HASH@/$$($(GIT) rev-parse HEAD)/" top/package.yaml > sandbox/top/package.yaml
	echo "-- a remote, no pin" >> obs.txt
	$(call install,github:pinlib/dep)
	echo "-- a directory over a commit" >> obs.txt
	$(call install,--force ./dep)
	echo "-- a pin meets the local install" >> obs.txt
	$(call install,./top)
	echo "-- the directory is named beside it" >> obs.txt
	$(call install,./top ./dep)
	echo "-- forced" >> obs.txt
	$(call install,--force ./top)
	echo "-- forced, with the directory named" >> obs.txt
	$(call install,--force ./top ./dep)
	echo "-- a commit of a local repository" >> obs.txt
	$(call install,--force "./remote/pinlib/dep@hash:$$($(GIT) rev-parse HEAD)")

clean:
	rm -rf sandbox *.err
