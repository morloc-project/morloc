#!/usr/bin/env python3
"""Writes x86_64.s, the memory routines of standalone executables (SOLO-15).

    git clone --filter=blob:none --no-checkout https://github.com/llvm/llvm-project
    git -C llvm-project sparse-checkout set libc
    git -C llvm-project checkout 6dfe1677ab8dffbc6ec13d53a1e0215d75147689
    regenerate.py llvm-project [CLANG++]

The routines are LLVM libc's, compiled unmodified. This script only renames
symbols and labels, and refuses output that could not stand in for the C
library's: a call, a symbol from elsewhere, or an address fixed at link time.
"""
import os
import re
import subprocess
import sys

COMMIT = "6dfe1677ab8dffbc6ec13d53a1e0215d75147689"  # llvmorg-23.1.1
CLANG = "23"
ROUTINES = ["memcpy", "memmove", "memcmp"]
NAMESPACE = "__llvm_libc_morloc"
FLAGS = [
    "-S", "-std=c++20", "-O2", "--target=x86_64-unknown-linux-gnu", "-march=x86-64",
    # Else the compiler may turn a copying loop into a call to memcpy.
    "-fno-builtin", "-ffreestanding",
    "-fPIC", "-fno-stack-protector", "-fcf-protection=none",
    "-fno-exceptions", "-fno-rtti", "-fasynchronous-unwind-tables",
    "-fno-ident", "-fno-addrsig", "-mllvm", "-inline-threshold=100000",
    f"-DLIBC_NAMESPACE={NAMESPACE}", "-DLIBC_COPT_PUBLIC_PACKAGING", "-DLIBC_ERRNO_MODE=6",
]
KEPT = {
    ".cfi_startproc", ".cfi_endproc", ".cfi_def_cfa_offset", ".cfi_offset", ".cfi_restore",
    ".cfi_def_cfa_register", ".cfi_def_cfa", ".cfi_remember_state", ".cfi_restore_state",
    ".cfi_adjust_cfa_offset", ".p2align", ".long",
}
DROPPED = {".file", ".hidden", ".globl", ".type", ".size", ".set", ".att_syntax"}


def die(message):
    sys.exit(f"regenerate.py: {message}")


def convert(name, text):
    """The body of one routine, its symbol and labels made this file's own."""
    if "{" in text or "}" in text:
        die(f"{name}: a brace would be read by global_asm!")
    out = [f"    .globl morloc_{name}", f"    .hidden morloc_{name}", f"    .type morloc_{name},@function"]
    labels = set()
    for raw in text.splitlines():
        line = raw.split("#")[0].strip()
        if not line:
            continue
        word = line.split()[0]
        if line.endswith(":"):
            label = line[:-1]
            if label.startswith(".L"):
                labels.add(label)
            elif label == name:
                line = f"morloc_{name}:"
            elif NAMESPACE not in label:
                die(f"{name}: unknown symbol {label}")
            else:
                die(f"{name}: a second function, {label}, was not inlined")
        elif word == ".prefalign":
            # Assemblers before LLVM 23 have no such directive.
            line = ".p2align 4"
        elif word == ".text":
            line = ".text"
        elif word == ".section":
            if ".note.GNU-stack" in line:
                continue
            if not line.split()[1].startswith(".rodata"):
                die(f"{name}: unknown section {line}")
            line = '.section .rodata.morloc_mem,"a",@progbits'
        elif word in DROPPED:
            continue
        elif word.startswith("."):
            if word not in KEPT:
                die(f"{name}: unknown directive {line}")
            if word == ".long" and not re.fullmatch(r"\.long\s+(\.L\w+)-(\.L\w+)", line):
                die(f"{name}: not a relative offset: {line}")
        else:
            if word.startswith("call") or "@" in line:
                die(f"{name}: reaches outside itself: {line}")
            if word.startswith("j") and not re.fullmatch(r"j\w+\s+(\.L\w+|\*%\w+)", line):
                die(f"{name}: jumps outside itself: {line}")
            for symbol in re.findall(r"([A-Za-z_.][\w.]*)\(", line):
                if not symbol.startswith(".L"):
                    die(f"{name}: names an outside symbol: {line}")
        line = re.sub(r"\.L(\w+)", rf".Lmorloc_{name}_\1", line)
        out.append(line if line.endswith(":") else "    " + re.sub(r"\s+", " ", line))
    used = set(re.findall(r"\.Lmorloc_\w+", "\n".join(l for l in out if not l.endswith(":"))))
    missing = used - {f".Lmorloc_{name}_{l[2:]}" for l in labels}
    if missing:
        die(f"{name}: labels used and not made: {missing}")
    # The jump tables may be last.
    out += ["    .text", f"    .size morloc_{name}, .Lmorloc_{name}_func_end0-morloc_{name}"]
    return "\n".join(out)


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    llvm, clang = sys.argv[1], (sys.argv[2:] or ["clang++"])[0]
    commit = subprocess.check_output(["git", "-C", llvm, "rev-parse", "HEAD"], text=True).strip()
    if commit != COMMIT:
        die(f"{llvm} is at {commit}, not {COMMIT}")
    if subprocess.check_output(["git", "-C", llvm, "status", "--porcelain", "--", "libc"], text=True).strip():
        die(f"{llvm}/libc has changes")
    version = subprocess.check_output([clang, "--version"], text=True)
    major = re.search(r"clang version (\d+)", version)
    if not major or major.group(1) != CLANG:
        die(f"needs clang {CLANG}, found: {version.splitlines()[0]}")
    env = {k: v for k, v in os.environ.items() if k not in ("CPATH", "CPLUS_INCLUDE_PATH", "CCC_OVERRIDE_OPTIONS")}
    libc = os.path.join(llvm, "libc")
    parts = []
    for name in ROUTINES:
        source = os.path.join(libc, "src", "string", name + ".cpp")
        text = subprocess.check_output([clang, *FLAGS, "-I", libc, source, "-o", "-"], text=True, env=env)
        parts.append(convert(name, text))
    head = f"# Made by regenerate.py from LLVM libc, commit {COMMIT}.\n# Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.\n# See LICENSE.TXT. SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception\n\n    .pushsection .text.morloc_mem,\"ax\",@progbits\n"
    body = "\n\n".join(parts).replace("    .text\n", '    .section .text.morloc_mem,"ax",@progbits\n')
    here = os.path.dirname(os.path.abspath(__file__))
    with open(os.path.join(here, "x86_64.s"), "w") as f:
        f.write(head + "\n" + body + "\n\n    .popsection\n")


if __name__ == "__main__":
    main()
