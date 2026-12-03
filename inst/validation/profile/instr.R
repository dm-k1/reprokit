# Profiling harness (throwaway, ADR 0041 point 1). Sourced by the copies prep.sh makes.
# Output folder: PROFILE_OUT. Never writes into inst/validation/results.
Sys.setenv(REPROKIT_VALIDATION_CORES = "1")
options(mc.cores = 1)
record_start <- function(...) invisible(); record_stop <- function() invisible()
finish_validation <- function(pass) invisible(pass)
.PDIR <- Sys.getenv("PROFILE_OUT", ".")
.cr <- new.env(); .cr$n <- list(); .cr$t <- list(); .cr$marks <- list()
.mark <- function(name) {
  .cr$marks[[length(.cr$marks) + 1L]] <- list(name = name, at = proc.time()[["elapsed"]], n = .cr$n, t = .cr$t)
}
.orig_cr <- get("check_reported", asNamespace("reprokit"))
.wrap_cr <- function(...) {
  a <- list(...)
  tst <- if (!is.null(a$test)) a$test[[1]] else if (length(a)) a[[1]][[1]] else "?"
  tst <- as.character(tst)
  t0 <- proc.time()[["elapsed"]]
  on.exit({
    dt <- proc.time()[["elapsed"]] - t0
    .cr$n[[tst]] <- (if (is.null(.cr$n[[tst]])) 0L else .cr$n[[tst]]) + 1L
    .cr$t[[tst]] <- (if (is.null(.cr$t[[tst]])) 0 else .cr$t[[tst]]) + dt
  })
  .orig_cr(...)
}
local({
  ns <- asNamespace("reprokit"); unlockBinding("check_reported", ns); assign("check_reported", .wrap_cr, ns)
  pe <- as.environment("package:reprokit")
  if (exists("check_reported", pe, inherits = FALSE)) { unlockBinding("check_reported", pe); assign("check_reported", .wrap_cr, pe) }
})
.save <- function(tag) {
  saveRDS(list(n = .cr$n, t = .cr$t, marks = .cr$marks, end = proc.time()[["elapsed"]]),
          file.path(.PDIR, paste0(tag, "_cr.rds")))
}
