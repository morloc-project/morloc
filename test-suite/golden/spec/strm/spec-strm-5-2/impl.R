sized <- function(ns, sink) for (n in ns) sink(seq_len(n) - 1)

texts <- function(sink) {
  sink(list(c("a", "b"), character(0)))
  sink(list())
  sink(list("c"))
}

add_size <- function(acc, xs) paste0(acc, length(xs), ":", format(sum(as.numeric(xs)), scientific = FALSE), " ")

add_text <- function(acc, xs) {
  paste0(acc, paste(vapply(xs, function(x) paste(x, collapse = ","), ""), collapse = "|"), "; ")
}

join <- function(a, b) paste0(a, b)

show <- function(s) paste0(s, "\n")
