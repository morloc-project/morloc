helper <- function(x) paste0("<", x, ">")
steps <- 0L

format.mark <- function(x, ...) helper(unclass(x))
s3 <- function(n) sapply(list(structure(n, class = "mark")), format)

setClass("Pt", representation(x = "numeric"))
setMethod("show", "Pt", function(object) cat(helper(object@x)))
setGeneric("twice", function(p) standardGeneric("twice"))
setMethod("twice", "Pt", function(p) new("Pt", x = p@x * 2))
s4 <- function(n) helper(twice(new("Pt", x = n))@x)
shown <- function(n) capture.output(print(new("Pt", x = n)))

`+.money` <- function(e1, e2) structure(list(n = e1$n + e2$n), class = "money")
Ops.weight <- function(e1, e2) helper(.Generic)
money <- function(n) {
  m <- structure(list(n = n), class = "money")
  w <- structure(n, class = "weight")
  paste(Reduce("+", list(m, m))$n, do.call("<", list(w, w)))
}

describe <- function(x) UseMethod("describe")
describe.default <- function(x) "none"
describe.mark <- function(x) helper("mark")
generic <- function(n) describe(structure(n, class = "mark"))

Counter <- setRefClass("Counter", fields = list(n = "numeric"),
  methods = list(up = function() { n <<- n + 1; helper(n) }))
ref <- function(n) { x <- Counter$new(n = n); x$up(); x$up() }

batches <- function(n, sink) for (i in seq_len(n)) sink(seq_len(i))
start <- local({
  self <- new.env()
  self$total <- 0L
  self$add <- function(xs) { self$total <- self$total + sum(xs); steps <<- steps + 1L }
  self
})
tally <- function() start
step <- function(acc, xs) { acc$add(xs); acc }
join <- function(a, b) { a$total <- a$total + b$total; a }
result <- function(acc) paste0(helper(acc$total), " in ", steps, " steps, from ", start$total, "\n")
