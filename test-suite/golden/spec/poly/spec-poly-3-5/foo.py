import pyarrow as pa


def mk():
    return pa.RecordBatch.from_pydict(
        {"x": pa.array([1, 2, 3], pa.int64()), "y": ["a", "b", "c"], "q": [1.5, 2.5, 3.5]}
    )


def mkInts():
    return pa.RecordBatch.from_pydict({"p": pa.array([1, 2, 3], pa.int64()), "s": pa.array([10, 20, 30], pa.int64())})


def size(x):
    return len(x)
