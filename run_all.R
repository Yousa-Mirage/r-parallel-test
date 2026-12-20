#!/usr/bin/env -S rig run
#
# Run the whole benchmark grid. Every configuration runs in a fresh R process
# (run_one.R), in a randomized order, with an optional cool-down in between.
#
#   ./run_all.R --profile smoke                   # quick check, ~minutes
#   ./run_all.R --profile full                    # the real thing
#   ./run_all.R --profile full --dry-run          # print the grid only
#
# Options:
#   --profile       smoke | full (see R/config.R)
#   --main-workers  workers for the fixed-size comparisons
#                   (default: 2 for smoke, min(8, available cores) for full)
#   --sweep         comma-separated worker counts for the scaling runs
#                   (default: 1,2 for smoke; 1, 2, 4, ... up to the available
#                   cores for full)
#   --workloads     comma-separated subset of workloads
#   --backends      comma-separated subset of backends
#   --cooldown      seconds to pause between runs (overrides the profile)
#   --seed          seed for the run order (default 1)
#   --compile       true (default) | false: byte-compile task functions
#   --out-dir       output directory (default results/<profile>-<host>-<time>)
#   --resume        continue an interrupted run in --out-dir: reuse its grid
#                   and order, skip configurations that already completed
#   --dry-run       print the grid and exit
#
# Output (in --out-dir):
#   raw.csv            one row per timed repetition (see R/measure.R raw_cols)
#   runs.csv           one row per configuration attempt: exit status, wall
#                      time, rows written, rows ok, status
#   completeness.txt   expected vs. recorded configurations and repetitions
#   grid.csv           the planned configurations, in run order
#   settings.csv       profile, workers, sweep, ... (reused by --resume)
#   environment.txt    hardware, R, BLAS, package versions, Slurm variables
#   system-*.txt       tools/sysinfo.sh snapshots at start and end
#   timelines/         memory timeline of every configuration
#   run.log            full output of every run_one.R process

local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  root <- if (is.na(script)) getwd() else dirname(normalizePath(script))
  for (f in c("workloads.R", "backends.R", "measure.R", "config.R")) {
    sys.source(file.path(root, "R", f), envir = globalenv())
  }
  assign(".bench_root", root, globalenv())
})

args <- parse_args()
profile <- arg_chr(args, "profile", "smoke")
cores <- unname(parallelly::availableCores())
p <- profiles[[profile]]
if (is.null(p)) stop("Unknown profile: ", profile, call. = FALSE)
main_workers <- as.integer(arg_num(args, "main-workers", p$main_workers %||% min(8, cores)))
sweep <- as.integer(arg_nums(args, "sweep", p$sweep %||% default_sweep(cores)))
cooldown <- arg_num(args, "cooldown", p$cooldown)
seed <- arg_num(args, "seed", 1)
compile <- !identical(tolower(arg_chr(args, "compile", "true")), "false")

resume <- isTRUE(as.logical(arg_chr(args, "resume", "FALSE")))
dry_run <- isTRUE(as.logical(arg_chr(args, "dry-run", "FALSE")))
host <- sys_host()

if (resume) {
  out_dir <- arg_chr(args, "out-dir")
  if (is.na(out_dir) || !file.exists(file.path(out_dir, "grid.csv"))) {
    stop("--resume needs --out-dir pointing at an existing run (with grid.csv)", call. = FALSE)
  }
  # Reuse the original plan exactly: same grid, order, run id and settings.
  grid <- utils::read.csv(file.path(out_dir, "grid.csv"), stringsAsFactors = FALSE)
  # Recompute the ids: older runs stored "n1e+05" where run_one.R writes
  # "n100000" (see config_id()).
  grid$config_id <- config_id(grid$workload, grid$backend, grid$workers, grid$n,
                              grid$size, grid$chunking, grid$data_mode)
  run_id <- readLines(file.path(out_dir, "run_id.txt"), n = 1L)
  st <- utils::read.csv(file.path(out_dir, "settings.csv"), stringsAsFactors = FALSE)
  st <- stats::setNames(st$value, st$key)
  profile <- st[["profile"]]
  p <- profiles[[profile]]
  main_workers <- as.integer(st[["main_workers"]])
  sweep <- as.integer(strsplit(st[["sweep"]], ",", fixed = TRUE)[[1]])
  cooldown <- arg_num(args, "cooldown", as.numeric(st[["cooldown"]]))
  compile <- as.logical(st[["compile"]])
  seed <- as.numeric(st[["seed"]])
} else {
  grid <- build_grid(profile, main_workers, sweep)
  if (!is.null(w <- arg_chrs(args, "workloads"))) grid <- grid[grid$workload %in% w, ]
  if (!is.null(bk <- arg_chrs(args, "backends"))) grid <- grid[grid$backend %in% bk, ]

  # Sequential runs first (they write the reference checksums), everything
  # else in a seeded random order to spread thermal and background effects.
  set.seed(seed)
  is_seq <- grid$backend == "sequential"
  grid <- rbind(grid[is_seq, ], grid[!is_seq, ][sample(sum(!is_seq)), ])
  rownames(grid) <- NULL
  grid$config_id <- config_id(grid$workload, grid$backend, grid$workers, grid$n,
                              grid$size, grid$chunking, grid$data_mode)
  grid$order <- seq_len(nrow(grid))
  run_id <- sprintf("%s-%s-%s", profile, host, format(Sys.time(), "%Y%m%d-%H%M%S"))
  out_dir <- arg_chr(args, "out-dir", file.path(.bench_root, "results", run_id))
}

cat(sprintf(
  "Profile %s: %d runs, main workers %d, sweep %s, %d available cores\n",
  profile, nrow(grid), main_workers, paste(sweep, collapse = ","), cores
))
if (dry_run) {
  print(table(grid$workload, grid$backend))
  quit(save = "no")
}

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_csv <- file.path(out_dir, "raw.csv")
runs_csv <- file.path(out_dir, "runs.csv")
log_file <- file.path(out_dir, "run.log")
stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")

# Keep BLAS/OpenMP single-threaded in every child process, so that workers do
# not oversubscribe cores behind the benchmark's back.
Sys.setenv(
  OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1",
  VECLIB_MAXIMUM_THREADS = "1"
)

# Record the environment (once per invocation; the first one is also
# environment.txt).
slurm_keep <- paste0(
  "^SLURM_(CPUS_ON_NODE|CPUS_PER_TASK|HINT|JOB_CPUS_PER_NODE|JOB_NUM_NODES|",
  "JOB_PARTITION|MEM_PER_NODE|NNODES|NTASKS|NPROCS|TASKS_PER_NODE)$"
)
env_lines <- function() {
  info <- hardware_info()
  pkgs <- c("future", "future.apply", "furrr", "future.mirai", "future.callr", "mirai",
            "nanonext", "purrr", "carrier", "mori", "mizu", "parallelly", "callr", "ps")
  env_vars <- Sys.getenv()
  env_vars <- env_vars[grepl("^(SLURM_|OMP_|OPENBLAS_|MKL_|VECLIB_|R_LIBS|RIG_)", names(env_vars))]
  # Only the resource-related Slurm variables: no user, account, or job ids.
  env_vars <- env_vars[!grepl("^SLURM_", names(env_vars)) | grepl(slurm_keep, names(env_vars))]
  c(
    sprintf("%s: %s", names(info), unlist(info)),
    sprintf("run_id: %s", run_id),
    sprintf("invocation: %s%s", stamp, if (resume) " (resume)" else ""),
    sprintf("profile: %s", profile),
    sprintf("main_workers: %d", main_workers),
    sprintf("sweep: %s", paste(sweep, collapse = ",")),
    sprintf("cooldown: %s", cooldown),
    sprintf("compile: %s", compile),
    sprintf("seed: %s", seed),
    sprintf("configurations: %d", nrow(grid)),
    sprintf("availableCores (all methods): %s",
            paste(names(parallelly::availableCores(which = "all")),
                  parallelly::availableCores(which = "all"), sep = "=", collapse = ", ")),
    sprintf("JIT level: %d", compiler::enableJIT(-1)),
    "",
    "External software:",
    sprintf("  %s: %s", names(extSoftVersion()), extSoftVersion()),
    sprintf("  LAPACK: %s (%s)", La_version(), La_library()),
    "",
    "Environment variables:",
    if (length(env_vars)) sprintf("  %s=%s", names(env_vars), env_vars) else "  (none)",
    "",
    utils::capture.output(utils::sessionInfo()),
    "",
    "Package versions:",
    vapply(pkgs, function(pkg) sprintf("  %s %s", pkg, utils::packageVersion(pkg)), character(1))
  )
}
# Home directory paths (BLAS, libraries) are written as ~.
writeLines(gsub(path.expand("~"), "~", env_lines(), fixed = TRUE),
           file.path(out_dir, sprintf("environment-%s.txt", stamp)))
if (!file.exists(file.path(out_dir, "environment.txt"))) {
  file.copy(file.path(out_dir, sprintf("environment-%s.txt", stamp)),
            file.path(out_dir, "environment.txt"))
}
if (!resume) {
  utils::write.csv(grid, file.path(out_dir, "grid.csv"), row.names = FALSE)
  writeLines(run_id, file.path(out_dir, "run_id.txt"))
  utils::write.csv(data.frame(
    key = c("profile", "main_workers", "sweep", "cooldown", "compile", "seed"),
    value = c(profile, main_workers, paste(sweep, collapse = ","), cooldown, compile, seed)
  ), file.path(out_dir, "settings.csv"), row.names = FALSE)
}

# Snapshot of the machine (CPU, NUMA, memory, cgroup, Slurm, load).
sysinfo <- function(label) {
  script <- file.path(.bench_root, "tools", "sysinfo.sh")
  if (.Platform$OS.type == "unix" && file.exists(script)) {
    invisible(system2("bash", shQuote(script),
                      stdout = file.path(out_dir, sprintf("system-%s-%s.txt", label, stamp)),
                      stderr = FALSE))
  }
}
sysinfo("start")

# Configurations that already completed (when resuming).
read_runs <- function() {
  if (!file.exists(runs_csv)) return(NULL)
  runs <- utils::read.csv(runs_csv, stringsAsFactors = FALSE)
  runs$config_id <- config_id(runs$workload, runs$backend, runs$workers, runs$n,
                              runs$size, runs$chunking, runs$data_mode)
  runs
}
# Ids of grid rows whose planned repetitions are all recorded ok in raw.csv
# (latest row per repetition). This is the ground truth for completeness;
# runs.csv only says what happened to each attempt.
complete_ids <- function() {
  if (!file.exists(out_csv)) return(character())
  raw <- utils::read.csv(out_csv, stringsAsFactors = FALSE)
  raw <- raw[!duplicated(raw[c("config_id", "rep")], fromLast = TRUE), ]
  ok <- table(raw$config_id[as.logical(raw$ok) %in% TRUE])
  n_ok <- as.integer(ok[grid$config_id])
  grid$config_id[!is.na(n_ok) & n_ok >= grid$reps]
}
count_rows <- function(cfg) {
  if (!file.exists(out_csv)) return(c(rows = 0, ok = 0))
  raw <- utils::read.csv(out_csv, stringsAsFactors = FALSE)
  raw <- raw[raw$config_id == cfg, , drop = FALSE]
  c(rows = nrow(raw), ok = sum(as.logical(raw$ok) %in% TRUE))
}
done_ids <- character()
if (resume) done_ids <- complete_ids()
todo <- which(!grid$config_id %in% done_ids)
cat(sprintf("%d of %d configurations to run%s\n", length(todo), nrow(grid),
            if (resume) sprintf(" (%d already complete)", nrow(grid) - length(todo)) else ""))

rscript <- file.path(R.home("bin"), "Rscript")
one <- file.path(.bench_root, "run_one.R")
started <- Sys.time()

for (k in seq_along(todo)) {
  i <- todo[k]
  g <- grid[i, ]
  cmd_args <- c(
    shQuote(one),
    "--workload", g$workload, "--backend", g$backend, "--workers", g$workers,
    "--n", g$n, "--size", g$size, "--chunking", g$chunking,
    "--data-mode", g$data_mode, "--reps", g$reps,
    "--out", shQuote(out_csv), "--run-id", run_id,
    "--ref-dir", shQuote(file.path(out_dir, "ref")),
    "--compile", tolower(compile)
  )
  elapsed_total <- as.numeric(difftime(Sys.time(), started, units = "mins"))
  cat(sprintf("[%d/%d, %.1f min] ", k, length(todo), elapsed_total))
  before <- count_rows(g$config_id)
  load_start <- loadavg_1m()
  t_start <- Sys.time()
  res <- suppressWarnings(system2(rscript, cmd_args, stdout = TRUE, stderr = TRUE,
                                  timeout = p$timeout))
  t_end <- Sys.time()
  status <- attr(res, "status") %||% 0L
  line <- if (length(res)) res else "(no output)"
  if (status != 0) {
    line <- c(line, sprintf("  !! exited with status %s%s", status,
                            if (status == 124) " (timeout)" else ""))
    # Record a failed row so the analysis knows this configuration broke.
    fail <- data.frame(
      run_id = run_id, config_id = g$config_id, host = host,
      timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
      workload = g$workload, backend = g$backend, family = get_backend(g$backend)$family,
      workers = g$workers, n = g$n, size = g$size, chunking = g$chunking,
      data_mode = g$data_mode, compiled = compile, ok = FALSE,
      error = sprintf("process exited with status %s", status)
    )
    append_csv(fail, out_csv, raw_cols)
  }
  after <- count_rows(g$config_id)
  rows_new <- after[["rows"]] - before[["rows"]]
  ok_new <- after[["ok"]] - before[["ok"]]
  run_status <- if (status == 124) {
    "timeout"
  } else if (status != 0) {
    "failed"
  } else if (ok_new >= g$reps) {
    "ok"
  } else {
    "incomplete"
  }
  attempt <- 1L + sum(read_runs()$config_id %in% g$config_id)
  append_csv(data.frame(
    run_id = run_id, config_id = g$config_id, order = g$order, attempt = attempt,
    workload = g$workload, backend = g$backend, workers = g$workers, n = g$n,
    size = g$size, chunking = g$chunking, data_mode = g$data_mode,
    reps_expected = g$reps, rows_written = rows_new, rows_ok = ok_new,
    exit_status = status, status = run_status,
    start = format(t_start, "%Y-%m-%dT%H:%M:%S"), end = format(t_end, "%Y-%m-%dT%H:%M:%S"),
    wall_s = round(as.numeric(difftime(t_end, t_start, units = "secs")), 2),
    loadavg_1m_start = load_start, host = host
  ), runs_csv)

  # Show only the summary line(s) run_one.R prints, plus any failure note.
  shown <- grep("^(tiny|sleep|heavy|unbalanced|data|result) |^  ", line, value = TRUE)
  cat(if (length(shown)) shown else tail(line, 5), sep = "\n")
  cat(sprintf("==== %s [%s] %s", g$config_id, run_status, format(t_start)), line,
      file = log_file, sep = "\n", append = TRUE)
  if (cooldown > 0 && k < length(todo)) Sys.sleep(cooldown)
}

sysinfo("end")

# Completeness check ------------------------------------------------------------
runs <- read_runs()
latest <- if (is.null(runs)) {
  data.frame(config_id = character(), status = character())
} else {
  runs[!duplicated(runs$config_id, fromLast = TRUE), ]
}
raw <- if (file.exists(out_csv)) utils::read.csv(out_csv, stringsAsFactors = FALSE) else NULL
# A configuration may have been recorded twice (interrupted after writing
# raw.csv, then rerun with --resume): keep the latest row per repetition.
if (!is.null(raw)) raw <- raw[!duplicated(raw[c("config_id", "rep")], fromLast = TRUE), ]
ok_rows <- if (is.null(raw)) 0L else sum(as.logical(raw$ok) %in% TRUE)
status_of <- latest$status[match(grid$config_id, latest$config_id)]
status_of[is.na(status_of)] <- "not run"
status_of[grid$config_id %in% complete_ids()] <- "ok"
status_of[status_of == "ok" & !grid$config_id %in% complete_ids()] <- "incomplete"
not_ok <- grid$config_id[status_of != "ok"]
report <- c(
  sprintf("run_id: %s", run_id),
  sprintf("checked: %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S")),
  sprintf("configurations planned: %d", nrow(grid)),
  sprintf("configurations complete: %d", sum(status_of == "ok")),
  sprintf("configurations not complete: %d", length(not_ok)),
  sprintf("  %s: %d", names(table(status_of)), as.integer(table(status_of))),
  sprintf("repetitions planned: %d", sum(grid$reps)),
  sprintf("repetitions recorded ok: %d", ok_rows),
  if (length(not_ok)) c("", "Not complete:", sprintf("  %s [%s]", not_ok, status_of[status_of != "ok"]))
)
writeLines(report, file.path(out_dir, "completeness.txt"))

cat(sprintf("\nDone in %.1f min. Results: %s\n",
            as.numeric(difftime(Sys.time(), started, units = "mins")), out_dir))
cat(report[3:7], sep = "\n")
if (length(not_ok)) {
  cat(sprintf("\n%d configuration(s) not complete; see completeness.txt. ", length(not_ok)),
      sprintf("Rerun them with: ./run_all.R --resume --out-dir %s\n", out_dir), sep = "")
  quit(save = "no", status = 1)
}
