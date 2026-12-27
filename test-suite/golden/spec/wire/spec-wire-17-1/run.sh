refused() {
    if ./nexus "$@" 2> last.err; then echo UNEXPECTED; return; fi
    grep -oE "'[^']*' is not a field.*|missing field.*|field .* is given twice.*|exactly [0-9]+ items|missing: .*|not a field: .*" last.err || cat last.err
}

for c in fromPy fromR fromNexus; do
    ./nexus $c '{"name":"a"}'
    ./nexus $c '{"at":{"line":3},"name":"a"}'
    ./nexus $c item.json
    ./nexus $c '["a",null,[1,2]]'
done
refused fromNexus '{"note":"a"}'
refused fromNexus '{"name":"a","Note":"b"}'
refused fromNexus '{"name":"a","at":{"line":1,"zzzz":2}}'
refused fromNexus '{"name":"a","name":"b"}'
refused fromNexus '["a"]'

./nexus unrolled --path p
./nexus unrolled --opts '{"path":"p"}' --label l
refused unrolled --opts '{"path":"p","sise":1}'

./nexus rows short.csv
./nexus rows full.tsv
refused rows missing.csv
refused rows unknown.csv

./nexus loaded item.json
refused loaded bad.json

for py in true false; do
    ./nexus made $py short
    ./nexus made $py nested
    for how in missing unknown inner; do refused made $py $how; done
done
refused made false twice
