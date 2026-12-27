.morloc.source("sib.R")
late <- function() { .morloc.source("late.R"); lateName }
own <- function(x) paste("built", sibName, late())
