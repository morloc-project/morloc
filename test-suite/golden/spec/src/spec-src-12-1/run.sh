# both DIR EXE: run each command of EXE from DIR
both() (
  cd "$1"
  "$2" py x 2>> "$TOP/obs.err" || echo failed
  "$2" r x 2>> "$TOP/obs.err" || echo failed
)
TOP=$PWD
M=$TOP/work/prog
mkdir work
cp -r prog "work/prog"
cp -r prog "work/a dir"
(cd work/prog && morloc make -o here main.loc) 2>> build.err &
(cd work && morloc make -o parent prog/main.loc) 2>> build.err &
(cd "work/a dir" && morloc make -o spaced main.loc) 2>> build.err &
(mkdir work/out && cd work/prog && morloc make --build-dir "$TOP/work/out" -o away main.loc) 2>> build.err &
wait
for exe in work/prog/here work/parent "work/a dir/spaced" work/out/away; do
  echo "--- $exe"
  both decoy "$TOP/$exe"
done
echo "--- a copy runs the original's files"
cp -a work/prog work/copy
cp -r decoy/. work/copy
both work/copy "$TOP/work/copy/here"

REAL=${MORLOC_STATE:-${MORLOC_HOME:-$HOME/.local/share/morloc}}
export MORLOC_STATE=$TOP/state
mkdir -p state/src/morloc/plane/std state/fdb
cp "$REAL/LAYOUT" state/
for m in root root-py root-r internal; do
  cp -r "$REAL/src/morloc/plane/std/$m" state/src/morloc/plane/std/
  cp "$REAL/fdb/std.$m.module" state/fdb/
done
echo "--- installed from its parent"
(cd work && morloc make --install -f prog/main.loc) 2>> build.err
cp -r decoy/. work/prog
both decoy "$MORLOC_STATE/exe/srcpaths/srcpaths"
both work "$MORLOC_STATE/exe/srcpaths/srcpaths"
morloc uninstall srcpaths >> build.err 2>&1
