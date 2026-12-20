#!/usr/bin/env -S rig run
#
# Worker startup cost on the local machine.
#
# For every backend and worker count, start a fresh R process that times
# "start the workers + run one trivial task" (the same definition as setup_s
# in run_one.R), then stops the workers. Repetitions are interleaved across
# configurations so that disk-cache and thermal effects are spread evenly.
#
#   ./tools/setup_local.R [--reps 5] [--workers 1,2,4,8] [--out results/setup-local]

root <- local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
})
sys.source(file.path(root, "R", "measure.R"), envir = globalenv())
args <- parse_args()
reps <- as.integer(arg_num(args, "reps", 5))
workers <- as.integer(arg_nums(args, "workers", c(1, 2, 4, 8)))
out_dir <- arg_chr(args, "out", file.path(root, "results", "setup-local"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_csv <- file.path(out_dir, "setup.csv")

backends <- c("mclapply", "psock", "future_multisession", "future_mirai",
              "mirai_map", "purrr_in_parallel", "mizu_map")

child <- '
root <- commandArgs(TRUE)[1]; backend <- commandArgs(TRUE)[2]
workers <- as.integer(commandArgs(TRUE)[3])
for (f in c("measure.R", "workloads.R", "backends.R")) {
  sys.source(file.path(root, "R", f), envir = globalenv())
}
b <- get_backend(backend)
t0 <- now()
state <- b$setup(workers)
invisible(b$run(state, trivial_workload(workers)))
setup_s <- now() - t0
b$teardown(state)
cat(sprintf("%.6f\n", setup_s))
'
child_file <- tempfile(fileext = ".R")
writeLines(child, child_file)
rscript <- file.path(R.home("bin"), "Rscript")
host <- sys_host()

grid <- expand.grid(backend = backends, workers = workers, stringsAsFactors = FALSE)
for (r in seq_len(reps)) {
  for (i in sample(nrow(grid))) {
    g <- grid[i, ]
    res <- suppressWarnings(system2(rscript, c(shQuote(child_file), shQuote(root), g$backend, g$workers),
                                    stdout = TRUE, stderr = FALSE))
    val <- suppressWarnings(as.numeric(utils::tail(res, 1)))
    row <- data.frame(host = host, timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
                      backend = g$backend, workers = g$workers, rep = r, setup_s = val)
    utils::write.table(row, out_csv, sep = ",", row.names = FALSE,
                       col.names = !file.exists(out_csv), append = file.exists(out_csv))
    cat(sprintf("rep %d  %-20s w=%-2d %.3fs\n", r, g$backend, g$workers, val))
    Sys.sleep(1)
  }
}
writeLines(c(sprintf("host: %s", host), sprintf("R: %s", R.version.string),
             sprintf("cpu: %s", paste(hardware_info(), collapse = "; "))),
           file.path(out_dir, "environment.txt"))
