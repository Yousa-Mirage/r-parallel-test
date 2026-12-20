#!/usr/bin/env -S rig run
#
# Run one benchmark configuration in a fresh R process and append one row per
# repetition to a CSV file.
#
#   rig run run_one.R --workload heavy --backend mirai_map --workers 4 \
#     --n 16 --reps 3 --out results/test/raw.csv
#
# Options:
#   --workload   tiny | sleep | heavy | unbalanced | data | result
#   --backend    see R/backends.R
#   --workers    number of workers (ignored by "sequential")
#   --n          number of tasks
#   --size       MB of input ("data") or MB per result ("result")
#   --chunking   default | per_worker
#   --data-mode  plain | mori
#   --reps       timed repetitions (after one untimed warm-up)
#   --out        CSV file to append to
#   --run-id     identifier of the whole benchmark run
#   --ref-dir    directory for cached reference checksums
#   --compile    true (default) | false: byte-compile task functions up front.
#                false reproduces the fork/JIT pitfall (see R/workloads.R)

local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  root <- if (is.na(script)) getwd() else dirname(normalizePath(script))
  sys.source(file.path(root, "R", "measure.R"), envir = globalenv())
  # The compile option must be set before the workloads are defined.
  options(bench.compile = !identical(tolower(parse_args()[["compile"]]), "false"))
  # On a loaded node with packages on NFS, 32 PSOCK workers can take over two
  # minutes to start (furrr_multisession w32 hit the 120 s default on our cluster).
  # Setup time is measured separately, so give it room instead of failing.
  options(parallelly.makeNodePSOCK.connectTimeout = 600,
          parallelly.makeNodePSOCK.timeout = 30 * 24 * 3600)
  for (f in c("workloads.R", "backends.R")) {
    sys.source(file.path(root, "R", f), envir = globalenv())
  }
  assign(".bench_root", root, globalenv())
})

args <- parse_args()
workload <- arg_chr(args, "workload")
backend <- arg_chr(args, "backend")
workers <- as.integer(arg_num(args, "workers", 1))
n <- as.integer(arg_num(args, "n"))
size <- arg_num(args, "size")
chunking <- arg_chr(args, "chunking", "default")
data_mode <- arg_chr(args, "data-mode", "plain")
reps <- as.integer(arg_num(args, "reps", 3))
out <- arg_chr(args, "out", file.path(.bench_root, "results", "adhoc", "raw.csv"))
run_id <- arg_chr(args, "run-id", format(Sys.time(), "%Y%m%d-%H%M%S"))
ref_dir <- arg_chr(args, "ref-dir", file.path(dirname(out), "ref"))
interval <- arg_num(args, "sample-interval", 0.1)

if (backend == "sequential") workers <- 1L
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
dir.create(ref_dir, recursive = TRUE, showWarnings = FALSE)

b <- get_backend(backend)
wl <- make_workload(workload, n, size)

# Reference checksum: computed sequentially once per workload/n/size and
# cached, so parallel runs can be checked without recomputing it.
ref_file <- file.path(ref_dir, sprintf("%s_n%s_s%s.rds", workload, n, size))
ref <- if (file.exists(ref_file)) readRDS(ref_file) else NULL
if (is.null(ref) && backend != "sequential") {
  ref <- result_checksum(call_named(lapply, c(list(X = wl$xs, FUN = wl$f), wl$const)))
  saveRDS(ref, ref_file)
}

# Share large inputs through mori before workers start; time it separately.
share_s <- NA_real_
if (data_mode == "mori") {
  t0 <- now()
  wl$const <- lapply(wl$const, function(x) if (is.object(x) || length(x) > 1e4) mori::share(x) else x)
  share_s <- now() - t0
}

chunked <- chunking == "per_worker"
run_wl <- if (chunked) chunk_workload(wl, workers) else wl
warm_wl <- run_wl
warm_wl$xs <- run_wl$xs[seq_len(min(length(run_wl$xs), workers))]

timeline_file <- tempfile("timeline-", fileext = ".csv")
sampler <- start_sampler(timeline_file, interval)
# Wait until the sampler has recorded a few samples, so that the baseline
# (before any worker starts) is known.
wait_until <- now() + 15
while (nrow(read_timeline(timeline_file)) < 3 && now() < wait_until) Sys.sleep(interval)
t_base <- now()
load_1m <- loadavg_1m()

rows <- list()
err <- NA_character_
setup_s <- warmup_s <- teardown_s <- NA_real_
state <- NULL

tryCatch({
  t0 <- now()
  state <- b$setup(workers)
  invisible(b$run(state, trivial_workload(workers)))
  setup_s <- now() - t0

  t0 <- now()
  invisible(b$run(state, warm_wl))
  warmup_s <- now() - t0

  for (r in seq_len(reps)) {
    invisible(gc(verbose = FALSE))
    t0 <- now()
    res <- tryCatch(b$run(state, run_wl), error = function(e) e)
    t1 <- now()
    rep_err <- if (inherits(res, "error")) conditionMessage(res) else NA_character_
    ok <- NA
    if (is.na(rep_err)) {
      cs <- result_checksum(flatten_result(res, chunked))
      if (backend == "sequential" && !file.exists(ref_file)) saveRDS(cs, ref_file)
      ref <- if (file.exists(ref_file)) readRDS(ref_file) else cs
      ok <- checksum_ok(cs, ref)
    }
    rm(res)
    rows[[r]] <- data.frame(rep = r, t0 = t0, t1 = t1, elapsed_s = t1 - t0, ok = ok,
                            error = rep_err)
  }
}, error = function(e) {
  err <<- conditionMessage(e)
})

if (!is.null(state)) {
  t0 <- now()
  tryCatch(b$teardown(state), error = function(e) NULL)
  teardown_s <- now() - t0
}
Sys.sleep(2 * interval)
stop_sampler(sampler)
tl <- read_timeline(timeline_file)

# Keep the full memory timeline; raw.csv has each repetition's t0/t1, so the
# two can be joined to plot memory over time.
tl_dir <- file.path(dirname(out), "timelines")
dir.create(tl_dir, showWarnings = FALSE)
cfg_id <- config_id(workload, backend, workers, n, size, chunking, data_mode)
utils::write.csv(cbind(run_id = run_id, config_id = cfg_id, tl),
                 file.path(tl_dir, paste0(cfg_id, ".csv")), row.names = FALSE)

if (length(rows) == 0L) {
  rows <- list(data.frame(rep = NA_integer_, t0 = NA_real_, t1 = NA_real_,
                          elapsed_s = NA_real_, ok = FALSE, error = err))
}
res <- do.call(rbind, rows)

base_tl <- tl[tl$time <= t_base, , drop = FALSE]
res$baseline_rss_mb <- if (nrow(base_tl)) stats::median(base_tl$rss_mb) else NA_real_
res$baseline_pss_mb <- if (nrow(base_tl)) stats::median(base_tl$pss_mb) else NA_real_
res$peak_rss_mb <- mapply(function(a, z) window_peak(tl, a, z, interval, "rss_mb"), res$t0, res$t1)
res$peak_pss_mb <- mapply(function(a, z) window_peak(tl, a, z, interval, "pss_mb"), res$t0, res$t1)

info <- hardware_info()
out_df <- data.frame(
  run_id = run_id,
  config_id = cfg_id,
  host = info$host,
  timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
  workload = workload,
  backend = backend,
  family = b$family,
  workers = workers,
  n = n,
  size = size,
  chunking = chunking,
  data_mode = data_mode,
  compiled = getOption("bench.compile"),
  rep = res$rep,
  elapsed_s = round(res$elapsed_s, 6),
  setup_s = round(setup_s, 6),
  warmup_s = round(warmup_s, 6),
  teardown_s = round(teardown_s, 6),
  share_s = round(share_s, 6),
  ok = res$ok,
  loadavg_1m = load_1m,
  baseline_rss_mb = res$baseline_rss_mb,
  peak_rss_mb = res$peak_rss_mb,
  baseline_pss_mb = res$baseline_pss_mb,
  peak_pss_mb = res$peak_pss_mb,
  t0 = sprintf("%.4f", res$t0),
  t1 = sprintf("%.4f", res$t1),
  error = ifelse(is.na(res$error), err, res$error)
)

append_csv(out_df, out, raw_cols)

status <- if (all(out_df$ok %in% TRUE)) "ok" else "FAILED"
cat(sprintf(
  "%-10s %-20s w=%-3d n=%-7d %-10s %-5s median=%.3fs setup=%.2fs %s\n",
  workload, backend, workers, n, chunking, data_mode,
  stats::median(out_df$elapsed_s), setup_s, status
))
if (status != "ok") {
  msg <- unique(stats::na.omit(out_df$error))
  if (length(msg)) cat("  error:", msg[1], "\n")
}
