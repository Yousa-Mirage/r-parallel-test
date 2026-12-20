#!/usr/bin/env -S rig run
#
# Two byte-compilation pitfalls that make pure-R code run several times
# slower in parallel workers. Each case runs the same scalar loop, 4 tasks on
# 2 workers, and prints the median per-task time measured inside the worker.
#
#   ./tools/pitfalls.R
#
# 1. Fork: R disables its JIT compiler in forked children
#    (parallel::mcparallel, so mclapply() and future's multicore). A function
#    the parent never called, and so never JIT-compiled, runs in the AST
#    interpreter in every child.
#
# 2. Crates: purrr::in_parallel() uses carrier::crate(), which replaces the
#    environment of the function and of every closure passed through `...`.
#    That drops their bytecode, and R's JIT does not compile closures living
#    in such non-global environments, so they stay interpreted for good.
#    Functions from package namespaces are not affected.

k <- 3e7
loop <- function(k) {
  s <- 0
  for (i in seq_len(k)) s <- s + sqrt(i)
  s
}

per_task <- function(f) {
  function(k) system.time(f(k))[["elapsed"]]
}

report <- function(label, times) {
  cat(sprintf("%-58s %6.2f s per task\n", label, stats::median(unlist(times))))
}

cat(sprintf("R %s, JIT level %d in this process\n\n",
            getRversion(), compiler::enableJIT(-1)))

# Reference: in this process -----------------------------------------------
report("main process, compiled", list(system.time(compiler::cmpfun(loop)(k))[["elapsed"]]))

# 1. Fork ---------------------------------------------------------------------
uncompiled <- eval(quote(function(k) {
  s <- 0
  for (i in seq_len(k)) s <- s + sqrt(i)
  s
}))
report("mclapply, function never called in parent",
       parallel::mclapply(rep(k, 4), per_task(uncompiled), mc.cores = 2))
report("mclapply, compiler::cmpfun() before forking",
       parallel::mclapply(rep(k, 4), per_task(compiler::cmpfun(uncompiled)), mc.cores = 2))
cat(sprintf("  (JIT level inside a forked child: %d)\n\n",
            # mc.cores = 2: with a single core mclapply() does not fork at all.
            parallel::mclapply(1:2, function(i) compiler::enableJIT(-1), mc.cores = 2)[[1]]))

# 2. Crates ---------------------------------------------------------------------
mirai::daemons(2)
invisible(mirai::everywhere(NULL))

report("mirai_map, global function",
       mirai::mirai_map(rep(k, 4), function(k) system.time(loop(k))[["elapsed"]],
                        loop = loop)[])
report("purrr::in_parallel(), helper passed through ...",
       purrr::map(rep(k, 4), purrr::in_parallel(
         function(k) system.time(helper(k))[["elapsed"]], helper = loop
       )))
report("purrr::in_parallel(), loop written inline",
       purrr::map(rep(k, 4), purrr::in_parallel(function(k) {
         system.time({
           s <- 0
           for (i in seq_len(k)) s <- s + sqrt(i)
         })[["elapsed"]]
       })))
report("purrr::in_parallel(), helper wrapped in a list",
       purrr::map(rep(k, 4), purrr::in_parallel(
         function(k) system.time(helper[[1]](k))[["elapsed"]], helper = list(loop)
       )))

mirai::daemons(0)
