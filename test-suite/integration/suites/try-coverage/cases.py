#!/usr/bin/env python3
"""Programs with a failure at every position of a @try argument, in every place
a @try can stand (FAIL-7).

  cases.py batch LANG           one program; each command names the cases whose
                                result is wrong, so it prints an empty string
  cases.py separate LANG K M    chunk K of M with one command per case, and the
                                result each must have at 0 and at 3
"""
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))

LANGS={"py":("Py","lib.py"),"r":("R","lib.R"),"cpp":("Cpp","lib.hpp"),"rust":("Rust","lib.rs")}
FOREIGN={"py":"r","r":"py","cpp":"py","rust":"py"}
# how the hole fails when n < 1; no @try catches a failure to send a value
HOLES={"throw":"(chk {n})","native":"(boom {n})","const":"(gate {n} (chk 0))","foreign":"(fboom {n})","send":"(valP (mkP {n}))"}
# pure expressions of type Int around a hole H
PURE={
 "bare":"{H}", "arg":"(add 1 {H})", "marg":"(plus2 1 {H})", "depth":"(d1 {H})", "op":"({H} + 1)",
 "tuple":"(total ({H}, 2))", "list":"(sumL [1, {H}])", "record":"(useR {{ra = {H}, rb = 1}})",
 "ctor":"(unbox (Box {H}))", "cond":"(? {H} > 0 = 1 : 2)", "arm":"(? {n} < 9 = {H} : 2)",
 "elsearm":"(? {n} > 9 = 1 : {H})", "scrut":"(match (Box {H}) | (Box k) = k)",
 "marm":"(match (Box {n}) | (Box k) = add k {H})", "let":"(let y = {H} in add y 1)",
 "let2":"(let y = {H} in add y y)", "letu":"(let y = add 1 {n} in add y {H})",
 "lam":"((\\k -> add k {H}) 1)", "lamarg":"((\\k -> add k 1) {H})", "hof":"(apply1 (\\k -> add k {H}) 1)",
 "map":"(sumL (map (\\k -> add k {H}) [1, 2]))", "fold":"(fold (\\a k -> add a (add k {H})) 0 [1, 2])",
 "part":"(apply1 (add {H}) 1)", "str":'(? "#{{show {H}}}" == "3" = 1 : 2)', "eq":"(? {H} == 3 = 1 : 2)",
 "opt":"(optTag {H})", "wherein":"(viaWhere {H})", "tail":"(loopT 3 {H})", "nontail":"(loopN 3 {H})",
 "innertry":"(orElse (@try (add 1 1)) {H})", "cls":"(meth {H})",
}
# morloc functions that fail in their body, called by name
FUNS={"fbody":"(chk {n})","floop":"(downT 3 {n})","frec":"(downN 3 {n})","fwhere":"(wbad {n})","flet":"(lbad {n})","fidx":"(idx {n})","fconst":"(gconst {n})","fslice":"(slz {n})","fwheretry":"(wbad2 {n})","ftop":"(plusTop {n})","fcfun":"(cfun {n})","fpick":"(pickedF {n})","fwpick":"(wherePicked {n})"}
# suspensions of type <Rand> Int
SUSP={
 "roll":"(roll {n})","rollarg":"(roll (chk {n}))","act":"(act {n})","actlet":"(actLet {n})","actwhere":"(actWhere {n})","actrec":"(actRec 3 {n})",
 "do":"(do {{ x <- roll 5; add x (chk {n}) }})","dolet":"(do {{ let y = chk {n}; x <- roll 5; add x y }})",
 "letdo":"(let y = chk {n} in roll y)","cond":"(? {n} < 9 = act {n} : roll 1)","condc":"(? chk {n} < 9 = roll 1 : roll 2)",
 "field":"(.0 (act {n}, 1))","hof":"(applyS act {n})","staged":"(stagedS 1 {n})","twice":"(twiceS (act {n}))",
 "wrap":"(wrapS (act {n}))","elem":"(firstS [act {n}])","ctor":"(runJob (Job (act {n})))","lam":"((\\k -> act k) {n})","anno":"(act {n} :: <Rand> Int)","const":"(roll (gate {n} (chk 0)))","fact":"(factS {n})","pfree":"(pfreeS {n})","stagew":"(stagedW {n} 1)","ap1":"(apply1 act {n})","ap2":"(apply2 stagedW {n} 1)","ap1st":"(apply1 (stagedW {n}) 1)","mapel":"(firstS (map act [{n}]))","mapst":"(firstS (map (stagedS 1) [{n}]))","pfchk":"(pfchk {n})","deepA":"(act2 {n})","gen":"(genS {n} 1)","gencall":"(pickG {n} (roll 1))","mut":"(mutA 3 {n})","susc":"(suspC {n})","cact":"(cact (chk {n}))","picked":"(pickedS {n})","given":"(givenS {n})",
 "ap1let":"(let p = stagedW {n} in p 1)","ap1fn":"(applyS (stagedW {n}) 1)",
 "stwhere":"(stagedV {n} 1)","stwlet":"(let p = stagedV {n} in p 1)","stwrec":"(applyR 2 (stagedV {n}) 1)","stlrec":"(applyR 2 (stagedW {n}) 1)","underlet":"(underLet {n})","lookup":"(lookedUp {n})","actrecf":"(applyR 2 act {n})",
 "lamhof":"(applyS (\\k -> ? k < 1 = @throw \"bad\" : roll k) {n})","lamlet":"(applyS (\\k -> let j = chk k in roll j) {n})","lamrec":"(runActs {{ first = \\k -> let j = chk k in roll j, second = 1 }} {n})","lamfld":"(runFn (Held (\\k -> roll (chk k))) {n})","alias":"(aliased {n})","mkgo":"(mkGo {n} (roll 1))","lamdo":"(applyS (\\k -> do {{ x <- roll 1; add x (chk k) }}) {n})",
}
# where a pure @try stands; T is the @try expression, giving Str through report
PCTX={
 "one":"rep (@try {E})",
 "pair":"join2 (rep (@try {E})) (rep (@try {E}))",
 "arm":'? {n} < 9 = rep (@try {E}) : "none"',
 "inmap":"joinL (map (\\q -> rep (@try (add q {E}))) [1, 2])",
 "held":"let t = @try {E} in join2 (rep t) (rep t)",
 "tryf":"tryF (\\q -> add q {E}) 1",
 "nested":"rep (@try (orZero (@try {E})))",
 "tryp":"tryP 2 (\\q -> add q {E})",
}
# contexts that also read the expression where it is never evaluated, or bind it
BESIDE={
 "part":"beside (sumL (map ((\\a b -> add a (add b {E})) 1) [])) (rep (@try {E}))",
 "lam":"beside (sumL (map (\\b -> add b {E}) [])) (rep (@try {E}))",
 "alt":"beside unchosen (rep (@try {E}))",
 "letv":"let v = {E} in rep (@try v)",
 "letf":"let p = ({E}, d1) in rep (@try (.0 p))",
}
STRICT_P={"letv","letf"}
SCTX={
 "bind":"do {{ r <- @try {E}; rep r }}",
 "two":"do {{ a <- @try {E}; b <- @try {E}; join2 (rep a) (rep b) }}",
 "safe":"safe {E}",
 "safe2":"safeVia {E}",
 "heldt":"do {{ let t = @try {E}; a <- t; b <- t; join2 (rep a) (rep b) }}",
 "after":"do {{ x <- roll 5; r <- @try {E}; rep r }}",
 "inarm":'? {n} < 9 = (do {{ r <- @try {E}; rep r }}) : (do "none")',
 "safeo":"safeO {E}",
 "trys":"tryS (\\q -> {E}) 1",
 "lets":"do {{ let s = {E}; r <- @try s; rep r }}",
 "safer":"safeR 2 {E}",
 "tryr":"tryR 2 (\\q -> {E})",
 "withf":"withF (\\q -> {E}) n",
 "withr":"withR {{ first = \\q -> {E}, second = 1 }} n",
}
# these compute the suspension from an argument that fails, so they fail before
# a function given the suspension, or a @try of a name bound to it, runs it (EVAL-1)
STRICT_S={"rollarg","letdo","condc","const","gencall","cact","mkgo"}

# cases that fail whatever the argument
ALWAYS = {"const", "fidx", "fconst", "fslice", "ftop", "fcfun", "fpick", "susc", "picked", "given", "underlet", "lookup"}
# generic functions, whose result does not take the coercion of safeo
GENERIC = {"ap1", "ap2", "ap1st", "gencall", "hof", "field", "elem", "mapel", "mapst", "ctor", "mkgo"}


def cases():
    """(name, type, body, result at 0, result at 3); a result FAILS is a failed command."""
    def at(kind, tag, shape, ctx, typ, template, expr, strict=False, never=False):
        low = "FAILS" if strict else "ok" if never else "caught"
        always = shape in ALWAYS or tag == "const"
        name = "X".join([kind] + ([tag] if tag else []) + [shape, ctx])
        return name, typ, template.format(E=expr, n="n"), low, low if always else "ok"

    for hole, h in HOLES.items():
        for shape, s in PURE.items():
            expr = s.replace("{H}", h).format(n="n")
            for ctx, c in PCTX.items():
                yield at("p", hole, shape, ctx, "Str", c, expr, strict=hole == "send")
    for shape, s in FUNS.items():
        for ctx, c in PCTX.items():
            yield at("f", "", shape, ctx, "Str", c, s.format(n="n"))
    for ctx, c in BESIDE.items():
        for shape, s in FUNS.items():
            yield at("b", "", shape, ctx, "Str", c, s.format(n="n"), ctx in STRICT_P)
        for hole in ("throw", "const"):
            for shape in ("bare", "tuple", "arm", "map", "part", "let2"):
                yield at("b", hole, shape, ctx, "Str", c, PURE[shape].replace("{H}", HOLES[hole]).format(n="n"), ctx in STRICT_P)
    for shape, s in SUSP.items():
        for ctx, c in SCTX.items():
            if ctx == "safeo" and shape in GENERIC:
                continue
            strict = shape in STRICT_S and ctx in ("lets", "safe", "safe2", "safeo", "safer")
            yield at("s", "", shape, ctx, "<Rand> Str", c, s.format(n="n"), strict, shape == "roll")


def program(lang, exports, body):
    name, lib = LANGS[lang]
    other, olib = LANGS[FOREIGN[lang]]
    with open(os.path.join(HERE, "prelude.loc")) as f:
        prelude = f.read()
    for k, v in (("@L", name), ("@OL", other), ("@F", os.path.join(HERE, lib)), ("@OF", os.path.join(HERE, olib))):
        prelude = prelude.replace('"%s"' % k if k in ("@F", "@OF") else "source %s " % k,
                                  '"%s"' % os.path.relpath(v) if k in ("@F", "@OF") else "source %s " % v)
    prelude = prelude.replace("type @L ", "type %s " % name).replace("type @OL ", "type %s " % other)
    return "module main (%s)\nimport root-%s\nimport root-%s\n%s\n%s" % (
        ", ".join(exports), lang, FOREIGN[lang], prelude, "\n".join(body))


def definition(name, typ, expr):
    return "%s :: Int -> %s\n%s n = %s\n" % (name, typ, name, "(%s)" % expr if expr.startswith("?") else expr)


def batch(lang, part=0, parts=1, size=40):
    chosen = [c for c in cases() if c[3] != "FAILS"][part::parts]
    body = [definition(n, t, e) for n, t, e, _, _ in chosen]
    exports = []
    for kind, effect in (("Str", False), ("<Rand> Str", True)):
        group = [c for c in chosen if c[1] == kind]
        for k in range(0, len(group), size):
            held = group[k:k + size]
            cmd = "%s%d" % ("runs" if effect else "pures", k // size)
            exports.append(cmd)
            checks = ['judge n "%s" "%s" "%s" %s' % (n, low, high, "r%d" % i if effect else "(%s n)" % n)
                      for i, (n, _, _, low, high) in enumerate(held)]
            if effect:
                binds = ["  r%d <- %s n" % (i, c[0]) for i, c in enumerate(held)]
                body.append("%s :: Int -> <Rand> Str\n%s n = do\n%s\n  wrongs [%s]\n" % (cmd, cmd, "\n".join(binds), ", ".join(checks)))
            else:
                body.append("%s :: Int -> Str\n%s n = wrongs [%s]\n" % (cmd, cmd, ", ".join(checks)))
    return exports, program(lang, exports, body)


def separate(lang, k, m, only=""):
    chosen = [c for c in cases() if re.search(only, c[0])][k::m]
    return chosen, program(lang, [c[0] for c in chosen], [definition(n, t, e) for n, t, e, _, _ in chosen])


if __name__ == "__main__":
    if sys.argv[1] == "batch":
        print(batch(sys.argv[2], *map(int, sys.argv[3:]))[1])
    else:
        print(separate(sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))[1])
