helper <- function() "nest"
.morloc.source("inner1.R")
source("inner2.R")
names_seen <- function(n) c(from_one(), from_two(), helper())
