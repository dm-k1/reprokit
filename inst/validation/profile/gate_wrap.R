.gt <- new.env(); .gt$run_t <- list(); .gt$run_n <- list(); .gt$make_t <- list(); .gt$cases_t <- list(); .gt$designs <- list()
.add <- function(l, g, v) { l[[g]] <- (if (is.null(l[[g]])) 0 else l[[g]]) + v; l }
for (.g in names(families)) local({
  g <- .g; f <- families[[g]]
  om <- f$make; orun <- f$run; oc <- f$cases
  f$make <- function() { t0 <- proc.time()[["elapsed"]]; r <- om(); .gt$make_t <- .add(.gt$make_t, g, proc.time()[["elapsed"]]-t0); .gt$designs <- .add(.gt$designs, g, length(r)); r }
  f$run <- function(paper, case) { t0 <- proc.time()[["elapsed"]]; r <- orun(paper, case); .gt$run_t <- .add(.gt$run_t, g, proc.time()[["elapsed"]]-t0); .gt$run_n <- .add(.gt$run_n, g, 1); r }
  families[[g]] <<- f
})
