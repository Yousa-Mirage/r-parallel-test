# Backend definitions --------------------------------------------------------
#
# Every backend is a list with:
#   setup(workers)    start workers, return a state object
#   run(state, wl)    map wl$f over wl$xs with the constant args wl$const,
#                     using the API's own default chunking/scheduling
#   teardown(state)   stop workers
#   family            "baseline", "parallel", "future", "mirai", "purrr", "mizu"
#   fork              TRUE if it relies on fork() (unavailable on Windows)
#
# `run()` always returns a list (or vector) of per-element results in order.

# Call `fun` with named `args` without inlining the (possibly huge) argument
# values into the call: the values live in an environment and the call
# refers to them by name. This keeps error messages and any match.call()
# inside the callee cheap.
call_named <- function(fun, args) {
  env <- list2env(args, parent = globalenv())
  env$.fun <- fun
  arg_syms <- lapply(names(args), as.name)
  names(arg_syms) <- names(args)
  eval(as.call(c(list(as.name(".fun")), arg_syms)), env)
}

# A trivial workload used to start/warm workers during setup.
trivial_workload <- function(workers) {
  list(xs = seq_len(workers), f = clean_fn(function(x) x), const = list())
}

# Helpers for families ------------------------------------------------------

future_backend <- function(strategy, family = "future", mapper = "future_lapply",
                           fork = FALSE) {
  list(
    family = family,
    fork = fork,
    setup = function(workers) {
      future::plan(strategy(), workers = workers)
      list(workers = workers)
    },
    run = function(state, wl) {
      if (mapper == "future_lapply") {
        call_named(
          future.apply::future_lapply,
          c(list(X = wl$xs, FUN = wl$f), wl$const)
        )
      } else {
        call_named(furrr::future_map, c(list(.x = wl$xs, .f = wl$f), wl$const))
      }
    },
    teardown = function(state) future::plan(future::sequential)
  )
}

mirai_daemons_setup <- function(dispatcher = TRUE) {
  function(workers) {
    mirai::daemons(workers, dispatcher = dispatcher)
    list(workers = workers)
  }
}

mirai_teardown <- function(state) mirai::daemons(0)

# Registry -----------------------------------------------------------------

backends <- list(
  sequential = list(
    family = "baseline",
    fork = FALSE,
    setup = function(workers) list(workers = 1L),
    run = function(state, wl) call_named(lapply, c(list(X = wl$xs, FUN = wl$f), wl$const)),
    teardown = function(state) invisible()
  ),

  mclapply = list(
    family = "parallel",
    fork = TRUE,
    setup = function(workers) list(workers = workers),
    run = function(state, wl) {
      res <- call_named(
        parallel::mclapply,
        c(list(X = wl$xs, FUN = wl$f), wl$const, list(mc.cores = state$workers))
      )
      errs <- vapply(res, inherits, logical(1), "try-error")
      if (any(errs)) stop("mclapply task failed: ", res[[which(errs)[1]]])
      res
    },
    teardown = function(state) invisible()
  ),

  psock = list(
    family = "parallel",
    fork = FALSE,
    setup = function(workers) list(cl = parallel::makeCluster(workers)),
    run = function(state, wl) {
      call_named(parallel::parLapply, c(list(cl = state$cl, X = wl$xs, fun = wl$f), wl$const))
    },
    teardown = function(state) parallel::stopCluster(state$cl)
  ),

  psock_mirai = list(
    family = "parallel",
    fork = FALSE,
    setup = function(workers) list(cl = parallel::makeCluster(workers, type = "MIRAI")),
    run = function(state, wl) {
      call_named(parallel::parLapply, c(list(cl = state$cl, X = wl$xs, fun = wl$f), wl$const))
    },
    teardown = function(state) parallel::stopCluster(state$cl)
  ),

  future_multisession = future_backend(function() future::multisession),
  future_multicore = future_backend(function() future::multicore, fork = TRUE),
  future_mirai = future_backend(function() future.mirai::mirai_multisession),
  future_callr = future_backend(function() future.callr::callr),
  furrr_multisession = future_backend(
    function() future::multisession,
    family = "future",
    mapper = "future_map"
  ),

  mirai_map = list(
    family = "mirai",
    fork = FALSE,
    setup = mirai_daemons_setup(dispatcher = TRUE),
    run = function(state, wl) mirai::mirai_map(wl$xs, wl$f, .args = wl$const)[.stop],
    teardown = mirai_teardown
  ),

  mirai_map_nodisp = list(
    family = "mirai",
    fork = FALSE,
    setup = mirai_daemons_setup(dispatcher = FALSE),
    run = function(state, wl) mirai::mirai_map(wl$xs, wl$f, .args = wl$const)[.stop],
    teardown = mirai_teardown
  ),

  purrr_in_parallel = list(
    family = "purrr",
    fork = FALSE,
    setup = mirai_daemons_setup(dispatcher = TRUE),
    run = function(state, wl) {
      # Uniform f(x, <const>) signature: the crate carries the task function
      # and its constant args, and calls it for each element.
      #
      # The task function travels inside a list on purpose. carrier re-crates
      # every closure passed through `...`, replacing its environment, which
      # drops its bytecode; and R's JIT never compiles closures that live in
      # such non-global environments, so a pure-R loop would run ~6x slower
      # (see pitfalls.R). Wrapped in a list it keeps its global environment
      # and bytecode, like with every other backend here.
      g <- function(x) do.call(task[[1]], c(list(x), task_const))
      # in_parallel() substitute()s `.f` and evaluates it in the global
      # environment, so a local function must be passed as a value (do.call
      # inlines it) rather than by name.
      crated <- do.call(
        purrr::in_parallel,
        list(g, task = list(wl$f), task_const = wl$const)
      )
      purrr::map(wl$xs, crated)
    },
    teardown = mirai_teardown
  ),

  mizu_map = list(
    family = "mizu",
    fork = FALSE,
    # The 30 s default startup timeout is too short for 32 workers on a loaded
    # node with packages on NFS (it failed twice on our cluster).
    setup = function(workers) {
      list(pool = mizu::mizu_pool(n_workers = as.integer(workers), startup_timeout = 600))
    },
    run = function(state, wl) {
      m <- call_named(mizu::mizu_map, c(list(.pool = state$pool, .x = wl$xs, .f = wl$f), wl$const))
      mizu::mizu_collect(m)
    },
    teardown = function(state) mizu::mizu_pool_stop(state$pool)
  )
)

backend_names <- function() names(backends)

get_backend <- function(name) {
  b <- backends[[name]]
  if (is.null(b)) stop("Unknown backend: ", name, call. = FALSE)
  b
}
