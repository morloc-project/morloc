include ../list.mk

BROKEN := $(STATE)/src/morloc/plane/golden/shapes-py/main.loc
TAB := $(shell printf '\t')

all: setup
	$(M) list golden/shapes:area > before.out 2>> build.err; echo "intact: exit $$?" >> obs.txt
	grep -c "shape_area" before.out >> obs.txt
	echo "module shapes-py (*)" > $(BROKEN)
	echo "import golden/shapes (" >> $(BROKEN)
	echo "--- list golden/shapes:area ---" >> obs.txt
	$(M) list golden/shapes:area > detail.out 2> detail.err; echo "exit $$?" >> obs.txt
	grep -c "shape_area" detail.out >> obs.txt || true
	grep -c "golden/shapes-py" detail.err >> obs.txt
	echo "--- list -a ---" >> obs.txt
	$(M) list -a > all.out 2> all.err; echo "exit $$?" >> obs.txt
	cut -f1,2 all.out | grep -c "golden/shapes-py$(TAB)module" >> obs.txt
	grep -c "golden/shapes-py" all.err >> obs.txt
	echo "--- list --json ---" >> obs.txt
	$(M) list --json golden/shapes > json.out 2> json.err; echo "exit $$?" >> obs.txt
	grep -c "golden/shapes-py" json.err >> obs.txt
	echo "--- list, an unreadable source ---" >> obs.txt
	if [ "$$(id -u)" = 0 ]; then printf 'exit 1\n1\n1\n' >> obs.txt; touch perm.err; else \
	  chmod 000 $(BROKEN); \
	  $(M) list -a > perm.out 2> perm.err; echo "exit $$?" >> obs.txt; \
	  chmod 644 $(BROKEN); \
	  cut -f1-3 perm.out | grep -c "golden/shapes$(TAB)term$(TAB)area" >> obs.txt; \
	  grep -c "golden/shapes-py" perm.err >> obs.txt; fi
	echo "--- list, a record that names no module ---" >> obs.txt
	echo '{"kind":"module","key":"","version":"1"}' > $(STATE)/fdb/golden.nameless.module
	$(M) list -a > nameless.out 2> nameless.err; echo "exit $$?" >> obs.txt
	cut -f1 nameless.out | grep -c '^$$' >> obs.txt || true
	grep -c "golden.nameless.module" nameless.err >> obs.txt
	echo "--- inventory, a record that names no module ---" >> obs.txt
	$(M) list > inv.out 2> inv.err; echo "exit $$?" >> obs.txt
	grep -c "golden/shapes " inv.out >> obs.txt
	grep -c "golden.nameless.module" inv.err >> obs.txt
	cat detail.err all.err json.err perm.err nameless.err inv.err >> build.err
