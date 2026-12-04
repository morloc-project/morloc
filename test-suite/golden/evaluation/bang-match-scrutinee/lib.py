import sys

def read_it(p):
    sys.stdout.write("RUN read_it\n")
    sys.stdout.flush()
    return (p, p + 1)
