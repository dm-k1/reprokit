# Rscript summarize.R <tag>  -> markdown on stdout
tag <- commandArgs(TRUE)[1]; P <- Sys.getenv("PROFILE_OUT", ".")
f <- function(n) file.path(P, n)
# markdown table in base R
kable <- function(x, digits = 2, row.names = TRUE) {
  x <- as.data.frame(x)
  x[] <- lapply(x, function(col) if (is.numeric(col)) format(round(col, digits), trim = TRUE) else as.character(col))
  head <- names(x); body <- as.matrix(x)
  if (!isFALSE(row.names)) { head <- c("", head); body <- cbind(rownames(x), body) }
  c(paste0("| ", paste(head, collapse = " | "), " |"),
    paste0("|", paste(rep("---", length(head)), collapse = "|"), "|"),
    paste0("| ", apply(body, 1, paste, collapse = " | "), " |"))
}
pk <- function(...) cat(kable(...), sep = "\n")
cat("### ", tag, "\n\n")
if (file.exists(f(paste0(tag, "_total.rds")))) cat("total elapsed (s):", round(readRDS(f(paste0(tag, "_total.rds"))), 1), "\n\n")
if (tag == "suite" && file.exists(f("suite_results.rds"))) {
  r <- readRDS(f("suite_results.rds")); a <- aggregate(real ~ file, r, sum)
  a$share <- round(100 * a$real / sum(a$real), 1); a <- a[order(-a$real), ]
  cat("Per file (s, % of total):\n\n"); pk(head(a, 20), digits = 1, row.names = FALSE)
  r <- r[order(-r$real), c("file", "test", "real")]; cat("\n\nTop 15 tests:\n\n"); pk(head(r, 15), digits = 1, row.names = FALSE)
}
if (file.exists(f(paste0(tag, "_cr.rds")))) {
  cr <- readRDS(f(paste0(tag, "_cr.rds")))
  if (length(cr$n)) { d <- data.frame(test = names(cr$n), calls = unlist(cr$n), secs = unlist(cr$t)); d$ms_per_call <- 1000 * d$secs / d$calls
    cat("\n\ncheck_reported calls:\n\n"); pk(d, digits = 2, row.names = FALSE) }
}
if (file.exists(f("gate_gt.rds"))) {
  g <- readRDS(f("gate_gt.rds")); nm <- names(g$run_t)
  d <- data.frame(family = nm, designs = unlist(g$designs[nm]), checks = unlist(g$run_n[nm]), run_s = unlist(g$run_t[nm]), make_s = unlist(g$make_t[nm]))
  d$ms_per_check <- 1000 * d$run_s / d$checks; cat("\n\nGate families:\n\n"); pk(d, digits = 2, row.names = FALSE)
}
if (file.exists(f(paste0(tag, "_summary.rds")))) {
  s <- readRDS(f(paste0(tag, "_summary.rds")))
  cat("\n\nTop 15 by total time (% of samples):\n\n"); pk(head(s$by.total[, c("total.pct", "self.pct")], 15), digits = 1)
  cat("\n\nTop 15 by self time:\n\n"); pk(head(s$by.self[, c("self.pct", "total.pct")], 15), digits = 1)
}
