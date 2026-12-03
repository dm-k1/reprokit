#!/bin/bash
# Makes the instrumented copies in $PROFILE_OUT/copies (tracked scripts are not changed). Run from the package root.
# GATE_SHARD / GATE_SHARDS select a slice of the gate's families (by family) through the gate's own
# `selected` / `keep`, so tasks, streams and data are those of the real gate.
set -e
V=inst/validation; H=$PWD/inst/validation/profile; O=${PROFILE_OUT:-.}/copies; mkdir -p $O
sed -e "s#^source(\"inst/validation/record.R\")#source(\"$H/instr.R\")#" \
    -e '/^tasks <- list()$/r '$H/gate_wrap.R \
    -e "s#^chunks <- par_run(tasks, run_chunk, seed, only = keep)#chunks <- par_run(tasks, run_chunk, seed, only = keep); saveRDS(as.list(.gt), file.path(.PDIR, 'gate_gt.rds'))#" \
    -e "s#^groups <- if (length(selected)#if (nzchar(Sys.getenv('GATE_SHARD'))) { k <- as.integer(Sys.getenv('GATE_SHARD')); m <- as.integer(Sys.getenv('GATE_SHARDS')); selected <- names(families)[seq_along(families) %% m == k %% m] }\n&#" \
    $V/check-false-positives.R > $O/gate.R
F=${PLANTED_PCT:-10}
sed -e "s#^source(\"inst/validation/record.R\")#source(\"$H/instr.R\")#" \
    -e "s/^n_papers <- 1000L/n_papers <- $((1000*F/100))L/" -e "s/^n_fact <- 600L/n_fact <- $((600*F/100))L/" \
    -e "s/^n_reg <- 1000L/n_reg <- $((1000*F/100))L/" -e "s/^n_new <- 800L/n_new <- $((800*F/100))L/" \
    -e 's/mc.cores = 6L/mc.cores = 1L/' \
    -e 's/^cases <- lapply(planted_groups/.mark("start_t_draw"); cases <- lapply(planted_groups/' \
    -e 's/^jobs <- do.call(c/.mark("t_jobs"); jobs <- do.call(c/' \
    -e 's/^outcome <- unlist/.mark("t_oracle_after_jobs"); outcome <- unlist/' \
    -e 's/^# Chi-squared planted errors ---/.mark("chisq"); #/' \
    -e 's/^# Factorial ANOVA planted errors ---/.mark("factorial"); #/' \
    -e 's/^# Regression family planted errors (ADR 0020) ---/.mark("regression"); #/' \
    -e 's/^# Cross-complete quantity planted errors (ADR 0031) ---/.mark("crosscomplete"); #/' \
    $V/check-planted-errors.R > $O/planted.R
for s in range-exactness known-answers; do
  sed -e "s#^source(\"inst/validation/record.R\")#source(\"$H/instr.R\")#" $V/check-$s.R > $O/$s.R
done
