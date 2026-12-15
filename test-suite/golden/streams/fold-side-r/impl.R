produce_fork <- function(sink) {
  job <- parallel::mcparallel({ sink(c(1L, 2L)); sink(c(3L)); NULL })
  invisible(parallel::mccollect(job))
}
keep_null <- function(acc, xs) NULL
count_up <- function(acc, xs) if (is.null(acc)) length(xs) else acc + length(xs)
merge <- function(a, b) if (is.null(a)) b else if (is.null(b)) a else a + b
show_opt <- function(x) if (is.null(x)) "null\n" else paste0(x, "\n")
