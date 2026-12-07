produce <- function(sink) sink(c(1, 2, 3))
add <- function(a, b) a + b
step <- function(acc, xs) list(acc[[1]], acc[[1]](acc[[2]] + as.integer(sum(xs))) - acc[[1]](0L))
merge <- function(a, b) list(a[[1]], a[[2]] + b[[2]])
show_at <- function(acc) paste0("f(count): ", acc[[1]](acc[[2]]), "\n")
