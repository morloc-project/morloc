import os

def env_of(name):
    return os.environ.get(name, "unset")
