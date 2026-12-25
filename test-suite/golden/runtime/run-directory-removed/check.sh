# LIFE-4, LIFE-8: no run leaves its directory behind. The launcher execs the
# nexus, so a run's directory names the process started here as its owner.
left() {
    grep -l "^$1 " /tmp/morloc.*/.owner 2> /dev/null | wc -l | tr -d ' '
}

run() {
    ./main "$@" > /dev/null 2>&1 &
    pid=$!
    wait $pid
    echo "[$*] status $? left $(left $pid)"
}

run -h
run -hh
run twice -h
run --json-help
run --version
run nosuch
run twice
run twice one
run twice 1

(umask 077; ./main -o out.json twice 2)
cat out.json
ls -l out.json | cut -c1-10
