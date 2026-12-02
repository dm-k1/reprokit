# Prepended to app.R in the browser build only (see export.R); inst/app/app.R is
# not changed. webR cannot install from source, so reprokit comes from the
# WebAssembly repository that the deploy-app workflow publishes next to the app.
# Its dependencies are resolved from that repository and repo.r-wasm.org.
# system.file(), not requireNamespace(): in shinylive webR replaces requireNamespace()
# with a version that installs from repo.r-wasm.org only and returns NULL on failure.
if (identical(R.version$os, "emscripten") &&
      !nzchar(system.file(package = "reprokit"))) {
  # Looked up by name so that shinylive::export() does not try to bundle webr.
  get("install", envir = asNamespace("webr"))(
    "reprokit",
    repos = c("@WASM_REPO@", "https://repo.r-wasm.org/")
  )
}

# Never run: lets shinylive::export() see packages that reprokit imports, so it
# bundles their WebAssembly binaries with the app.
if (FALSE) {
  library(commonmark)
  library(fontawesome)
  library(htmltools)
  library(yaml)
}

