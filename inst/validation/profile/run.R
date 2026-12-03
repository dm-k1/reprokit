# Rscript inst/validation/profile/run.R <script> <tag>   (cwd = package root, PROFILE_OUT set)
args <- commandArgs(TRUE); script <- args[1]; tag <- args[2]
P <- Sys.getenv("PROFILE_OUT", "."); dir.create(P, showWarnings = FALSE, recursive = TRUE)
pkgload::load_all(quiet = TRUE)
Rprof(file.path(P, paste0(tag, ".prof")), interval = 0.02)
t0 <- proc.time()[["elapsed"]]
res <- try(source(script, echo = FALSE))
Rprof(NULL)
total <- proc.time()[["elapsed"]] - t0
cat("TOTAL elapsed", total, "\n")
if (exists(".save")) .save(tag)
saveRDS(total, file.path(P, paste0(tag, "_total.rds")))
saveRDS(summaryRprof(file.path(P, paste0(tag, ".prof"))), file.path(P, paste0(tag, "_summary.rds")))
if (inherits(res, "try-error")) quit(status = 1L)
