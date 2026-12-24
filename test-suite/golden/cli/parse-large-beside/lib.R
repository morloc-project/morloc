rd <- function(path) as.integer(readLines(path))
both <- function(a, b) length(a) + length(b)
rdt <- function(path) arrow::arrow_table(x = arrow::Array$create(rd(path), type = arrow::int64()))
rows <- function(a, b) as.integer(sum(as.vector(a$x)) + sum(as.vector(b$x)))
