# per-test timing of tests/testthat (run under Rprof by run.R)
Sys.setenv(REPROKIT_VALIDATION_CORES = "2")
options(mc.cores = 2)
r <- as.data.frame(testthat::test_dir("tests/testthat", reporter = "silent", stop_on_failure = FALSE,
                                      package = "reprokit", load_package = "none"))
saveRDS(r, file.path(Sys.getenv("PROFILE_OUT", "."), "suite_results.rds"))
