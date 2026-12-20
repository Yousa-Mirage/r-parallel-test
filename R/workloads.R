# Workload definitions ------------------------------------------------------
#
# Each workload builder returns a list with:
#   xs     the vector/list to map over
#   f      the task function, called as f(x, <const>)
#   const  named list of constant extra arguments passed to every call
#   n      number of tasks
#
# Task functions only use their arguments and base R, and their environment
# is reset to the global environment, so that serializing them never drags
# along a large enclosing environment.
#
# They are also byte-compiled up front (unless option `bench.compile` is
# FALSE). This matters for fork-based backends: R's JIT compiler is disabled
# in forked children (parallel::mcparallel), so a function that was never
# called, and thus never JIT-compiled, in the parent runs in the AST
# interpreter in every child — about 5x slower for a scalar R loop. Socket
# workers (PSOCK, mirai, mizu) JIT-compile on first call and are unaffected.

clean_fn <- function(f) {
  environment(f) <- globalenv()
  if (isTRUE(getOption("bench.compile", TRUE))) f <- compiler::cmpfun(f)
  f
}

# Pure-R CPU burner: k iterations of a scalar loop (~0.28 s per 2e7 on an
# Apple M5). Deterministic, no RNG, no BLAS.
task_burn <- clean_fn(function(k) {
  s <- 0
  for (i in seq_len(k)) s <- s + sqrt(i)
  s
})

# W1: many tiny tasks — measures per-task overhead.
wl_tiny <- function(n) {
  list(
    xs = as.numeric(seq_len(n)),
    f = clean_fn(function(x) x + 1),
    const = list(),
    n = n
  )
}

# W2: sleep tasks — pure scheduling overhead without CPU contention.
wl_sleep <- function(n, secs = 0.01) {
  list(
    xs = seq_len(n),
    f = clean_fn(function(x, secs) {
      Sys.sleep(secs)
      x
    }),
    const = list(secs = secs),
    n = n
  )
}

# W3: balanced CPU-heavy tasks.
wl_heavy <- function(n, k = 3.5e7) {
  list(
    xs = rep(k, n),
    f = task_burn,
    const = list(),
    n = n
  )
}

# W4: unbalanced CPU tasks — heavy-tailed durations, sorted ascending so the
# longest tasks come last (worst case for static, contiguous chunking).
# The mean work per task is `mean_k` (~0.26 s on an Apple M5), so the total
# sequential time scales with `n`.
wl_unbalanced <- function(n, mean_k = 1.875e7) {
  rng <- withr_seed(42, stats::rexp(n))
  w <- sort(rng)
  k <- pmax(1, round(w / sum(w) * mean_k * n))
  list(xs = k, f = task_burn, const = list(), n = n)
}

# W5: large shared input — every task reads one column of a big data frame.
# `data_mode` is "plain" (ordinary R object) or "mori" (mori::share()).
wl_data <- function(n, size_mb) {
  ncol <- 8L
  nrow <- as.integer(size_mb * 1024^2 / 8 / ncol)
  df <- withr_seed(1, as.data.frame(matrix(stats::rnorm(nrow * ncol), ncol = ncol)))
  list(
    xs = seq_len(n),
    f = clean_fn(function(x, data) sum(data[[(x - 1L) %% length(data) + 1L]])),
    const = list(data = df),
    n = n
  )
}

# W6: large results — every task returns `result_mb` of doubles.
wl_result <- function(n, result_mb = 1) {
  len <- as.integer(result_mb * 1024^2 / 8)
  list(
    xs = seq_len(n),
    f = clean_fn(function(x, len) rep(as.numeric(x), len)),
    const = list(len = len),
    n = n
  )
}

# Evaluate `expr` with a fixed seed without disturbing the caller's RNG state.
withr_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit(
    if (is.null(old)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old, globalenv())
    }
  )
  set.seed(seed)
  expr
}

# Build a workload from its id, the number of tasks `n`, and an optional
# workload-specific `size` (MB of input for "data", MB per result for
# "result"; ignored otherwise). Numbers only, so they can be passed on the
# command line.
make_workload <- function(workload, n, size = NA) {
  switch(
    workload,
    tiny = wl_tiny(n),
    sleep = wl_sleep(n),
    heavy = wl_heavy(n),
    unbalanced = wl_unbalanced(n),
    data = wl_data(n, size_mb = size),
    result = wl_result(n, result_mb = if (is.na(size)) 1 else size),
    stop("Unknown workload: ", workload, call. = FALSE)
  )
}

# Turn a list of tasks into `workers` contiguous chunks, so that every backend
# runs exactly `workers` tasks ("per_worker" chunking). The chunk runner is
# itself a clean function; the original task function travels as `.task`
# (not `.f`, which would collide with the formals of purrr/mizu mappers).
chunk_workload <- function(wl, workers) {
  idx <- parallel::splitIndices(length(wl$xs), workers)
  list(
    xs = lapply(idx, function(i) wl$xs[i]),
    f = clean_fn(function(chunk, .task, ...) lapply(chunk, .task, ...)),
    const = c(list(.task = wl$f), wl$const),
    n = wl$n,
    chunked = TRUE
  )
}

# Flatten results to a plain vector/list for correctness checks.
flatten_result <- function(res, chunked = FALSE) {
  if (chunked) res <- unlist(res, recursive = FALSE)
  res <- unname(res)
  if (all(vapply(res, function(r) is.atomic(r) && length(r) == 1L, logical(1)))) {
    unlist(res)
  } else {
    res
  }
}
