count <- 100L
even <- function(n) if (n == 0) TRUE else odd(n - 1)
odd <- function(n) if (n == 0) FALSE else even(n - 1)
helper <- function(x) if (even(4)) paste0("file b:", x)
name <- function(x) helper(x)
`%+%` <- function(x, y) paste(x, "b", y)
size <- function(x) nchar(helper(x))
bump <- function(n) { count <<- count + n; count }
