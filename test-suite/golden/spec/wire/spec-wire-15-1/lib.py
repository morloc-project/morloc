import numpy as np


def bad_bytes(n):
    return b"ACGX"[:n]


def bad_numpy(n):
    return np.array([65, 67, 0][:n], dtype=np.uint8)
