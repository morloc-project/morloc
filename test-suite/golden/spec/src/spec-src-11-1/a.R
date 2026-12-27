count <- 0L
helper <- function(x) paste0("a:", x)
name <- function(x) helper(x)
`%+%` <- function(x, y) paste(x, "a", y)
size <- function(x) nchar(helper(x))
bump <- function(n) { count <<- count + n; count }
