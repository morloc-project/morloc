# Every export of ./nexus, one line each.
H='{"xs":[1.5,2],"name":"ab","n":7,"flag":true,"color":"Red","pair":[3,"c"],"opt":[4.5],"inner":{"ys":[8,9],"tag":"in"},"rows":[{"ys":[1],"tag":"r0"}]}'
N='{"xs":[],"name":"","n":0,"flag":false,"color":"Green","pair":[0,""],"opt":null,"inner":{"ys":[],"tag":""},"rows":[]}'
call() { r=$(./nexus --keep-null "$@" 2>> obs.err) || r=FAILED; echo "$1: $r"; }
for f in whole getXs getName getN getFlag getColor getPair getOpt getInner getRows lend giveXs giveName giveN \
         keep twice group groupDeep groupPart groupTwice deep pairPart optSum sameName pick isRed setSelf rebuild \
         spin spinSet overRows toPy; do
  call $f "$H"; call $f "$N"
done
for f in index slice indexRow; do call $f "$H"; done
call fresh 3
call freshTag 3
call setXs "$H" '[9]'
call setName "$H" new
call setN "$H" 11
call setColor "$H" '"Green"'
call setPair "$H" '[6,"z"]'
call setOpt "$H" null
call setOpt "$N" '[1]'
call setInner "$H" '{"ys":[0],"tag":"i"}'
call setRows "$H" '[]'
call setDeep "$H" d
call setTwo "$H" two
call setFresh 2 '[9]'
call setKeep "$H" '[9]'
call build
call capture "$H" '[1,2]'
call overList "[$H,$N]"
call fromPy 2
