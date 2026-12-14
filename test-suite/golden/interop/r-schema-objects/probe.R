addR <- function(a, b) a + b

applyR <- function(f, x) f(x)

# Every schema a codec holds: a bare schema, or the schema of a closure or
# wire codec and those of its parts.
codec_schemas <- function(codec) {
  if (inherits(codec, "mlc_closure_codec")) {
    c(list(codec$tuple_schema), do.call(c, lapply(codec$arg_codecs, codec_schemas)), codec_schemas(codec$res_codec))
  } else if (inherits(codec, "mlc_wire_codec")) {
    list(codec$schema)
  } else {
    list(codec)
  }
}

probe <- function(n) {
  m <- .__morloc
  table <- m$mlc_schema_table
  is_entry <- function(s) any(vapply(table, function(t) identical(s, t), logical(1)))
  codecs <- do.call(c, lapply(m$mlc_closure_table, function(e) c(e[[1]], e[[2]])))
  schemas <- do.call(c, lapply(codecs, codec_schemas))
  entries <- list(list("i4", NULL), list("<list>m11ai4", "m11ai4"))
  parsed <- m$morloc_schema_table(entries)
  again <- m$morloc_schema_table(entries)
  i4 <- parsed[[1]]
  rec <- parsed[[2]]
  copied <- m$mlc_fold_copy(list(i4, rec, table, m$mlc_closure_table))
  copied_codecs <- do.call(c, lapply(copied[[4]], function(e) c(e[[1]], e[[2]])))
  copied_schemas <- do.call(c, lapply(copied_codecs, codec_schemas))
  saved <- unserialize(serialize(rec, NULL))
  paste(c(
    paste("table entries are schema objects:", all(vapply(table, typeof, "") == "externalptr")),
    paste("closure tuple schema is a table entry:", is_entry(m$mlc_closure_schema)),
    paste0("closure codecs: ", length(codecs), ", all table entries: ", all(vapply(schemas, is_entry, logical(1)))),
    paste("text of a root:", m$morloc_schema_text(i4), m$morloc_schema_text(rec)),
    paste("one table per content:", identical(i4, again[[1]]) && identical(rec, again[[2]])),
    paste("round trip:", m$morloc_get_value(m$morloc_put_value(n, i4), i4)),
    paste("record round trip:", m$morloc_get_value(m$morloc_put_value(list(a = n), rec), rec)$a),
    paste("copied:", m$morloc_schema_text(copied[[1]]), m$morloc_get_value(m$morloc_put_value(list(a = n), copied[[2]]), copied[[2]])$a),
    paste("copied table texts equal:", identical(vapply(copied[[3]], m$morloc_schema_text, ""), vapply(table, m$morloc_schema_text, ""))),
    paste("copied closure codecs:", length(copied_schemas), all(nchar(vapply(copied_schemas, m$morloc_schema_text, "")) > 0)),
    paste("unserialized:", m$morloc_get_value(m$morloc_put_value(list(a = n), saved), saved)$a)
  ), collapse = "\n")
}

textSchema <- function(n) .__morloc$morloc_put_value(n, "i4")

textTable <- function(n) .__morloc$morloc_schema_table(list("i4"))

pairTable <- function(n) .__morloc$morloc_schema_table(list(list("i4", "f8")))
