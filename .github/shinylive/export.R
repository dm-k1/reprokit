# Export inst/app as a shinylive site, with reprokit installed in the browser from
# the WebAssembly repository. Usage: Rscript .github/shinylive/export.R <out-dir> [wasm-repo-url]
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args) >= 1) args[[1]] else "app-site"
wasm_repo <- if (length(args) >= 2) args[[2]] else "https://dm-k1.github.io/reprokit/wasm/"

build <- file.path(tempdir(), "app")
unlink(build, recursive = TRUE)
stopifnot(dir.create(build), file.copy("inst/app", tempdir(), recursive = TRUE))

boot <- sub("@WASM_REPO@", wasm_repo, readLines(".github/shinylive/bootstrap.R"),
            fixed = TRUE)
writeLines(c(boot, readLines(file.path(build, "app.R"))), file.path(build, "app.R"))

shinylive::export(build, out)
