# Benchmark grid ------------------------------------------------------------
#
# A profile describes which runs to make. `build_grid()` expands it into one
# row per run_one.R invocation. Every row is run in a fresh R process.

all_backends <- c(
  "sequential", "mclapply", "psock", "psock_mirai",
  "future_multisession", "future_multicore", "future_mirai", "future_callr",
  "furrr_multisession", "mirai_map", "mirai_map_nodisp",
  "purrr_in_parallel", "mizu_map"
)

# future.callr starts a fresh R process per future, so it is only included
# where per-task startup does not dominate everything (heavy tasks).
no_callr <- setdiff(all_backends, "future_callr")

fork_backends <- c("mclapply", "future_multicore")

default_sweep <- function(cores) {
  s <- c(1, 2, 4, 8, 16, 32, 64)
  s <- s[s <= cores]
  sort(unique(c(s, min(cores, 64))))
}

profiles <- list(
  smoke = list(
    main_workers = 2,
    sweep = c(1, 2),
    reps = c(tiny = 1, sleep = 1, heavy = 1, unbalanced = 1, data = 1, result = 1),
    cooldown = 0,
    timeout = 300,
    tiny_n = 200,
    sleep_per_worker = 10,
    heavy_per_worker = 2,
    unbalanced_per_worker = 4,
    data_mb = 20,
    result_n = 20,
    result_mb = 0.5
  ),
  full = list(
    reps = c(tiny = 5, sleep = 5, heavy = 3, unbalanced = 3, data = 3, result = 5),
    cooldown = 5,
    timeout = 1800,
    tiny_n = c(1e3, 1e4, 1e5),
    sleep_per_worker = 50,
    heavy_per_worker = 4,
    unbalanced_per_worker = 8,
    data_mb = c(100, 1000),
    result_n = 100,
    result_mb = 1
  )
)

# `main_workers`: worker count for the fixed-size comparisons (W1, W2, W5, W6).
# `sweep`: worker counts for the scaling runs (W3, W4).
build_grid <- function(profile_name, main_workers, sweep) {
  p <- profiles[[profile_name]]
  if (is.null(p)) stop("Unknown profile: ", profile_name, call. = FALSE)
  max_sweep <- max(sweep)

  row <- function(workload, backend, workers, n, size = NA, chunking = "default",
                  data_mode = "plain") {
    data.frame(
      workload = workload, backend = backend, workers = workers, n = n,
      size = size, chunking = chunking, data_mode = data_mode,
      reps = p$reps[[workload]]
    )
  }
  seq_or <- function(b, w) if (b == "sequential") 1 else w

  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- row(...)

  # W1: many tiny tasks, default vs. equalized (per-worker) chunking.
  for (n in p$tiny_n) {
    for (b in no_callr) {
      add("tiny", b, seq_or(b, main_workers), n)
      if (b != "sequential") add("tiny", b, main_workers, n, chunking = "per_worker")
    }
  }

  # W2: sleep tasks (10 ms each).
  for (b in no_callr) {
    add("sleep", b, seq_or(b, main_workers), p$sleep_per_worker * main_workers)
  }

  # W3: balanced heavy tasks, worker sweep, fixed total work.
  n_heavy <- p$heavy_per_worker * max_sweep
  add("heavy", "sequential", 1, n_heavy)
  for (b in setdiff(all_backends, "sequential")) {
    for (w in sweep) add("heavy", b, w, n_heavy)
  }

  # W4: unbalanced tasks, worker sweep, fixed total work.
  n_unb <- p$unbalanced_per_worker * max_sweep
  add("unbalanced", "sequential", 1, n_unb)
  for (b in setdiff(no_callr, "sequential")) {
    for (w in sweep) add("unbalanced", b, w, n_unb)
  }

  # W5: large shared input, plain vs. mori-shared. Fork backends share memory
  # by construction, so they only run the plain variant.
  for (mb in p$data_mb) {
    for (b in no_callr) {
      add("data", b, seq_or(b, main_workers), 2 * main_workers, size = mb)
      if (!b %in% c("sequential", fork_backends)) {
        add("data", b, main_workers, 2 * main_workers, size = mb, data_mode = "mori")
      }
    }
  }

  # W6: large results.
  for (b in no_callr) {
    add("result", b, seq_or(b, main_workers), p$result_n, size = p$result_mb)
  }

  grid <- do.call(rbind, rows)
  if (.Platform$OS.type == "windows") grid <- grid[!grid$backend %in% fork_backends, ]
  # mizu supports at most 64 workers per pool.
  grid <- grid[!(grid$backend == "mizu_map" & grid$workers > 64), ]
  rownames(grid) <- NULL
  grid
}
