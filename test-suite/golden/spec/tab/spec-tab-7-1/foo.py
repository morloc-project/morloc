import pyarrow as pa


def mk():
    return pa.RecordBatch.from_pydict({"x": pa.array([1, 2, 3], pa.int64()), "y": pa.array(["a", "b", "c"])})


def mk2():
    return pa.RecordBatch.from_pydict({"z": pa.array([4, 5, 6], pa.int64())})
