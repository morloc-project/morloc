import pyarrow as pa
def empty_slice(t): return t.slice(1, 0)
def null_cols(n): return pa.RecordBatch.from_arrays([pa.array([None]*n), pa.array([None]*n)], names=["a","b"])
def stream_slice(t): return pa.Table.from_batches([t.slice(1, 0)])
def stream_part(t): return pa.Table.from_batches([t.slice(0, 1), t.slice(1, 0), t.slice(1)])
