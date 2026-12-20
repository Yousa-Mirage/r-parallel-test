# Measurement utilities -----------------------------------------------------

now <- function() as.numeric(Sys.time())

# Command-line parsing: --key value or --key=value; flags without a value
# become TRUE. Returns a named list of strings.
parse_args <- function(args = commandArgs(TRUE)) {
  out <- list()
  i <- 1L
  while (i <= length(args)) {
    a <- args[[i]]
    if (identical(a, "--")) {
      i <- i + 1L
      next
    }
    if (!startsWith(a, "--")) stop("Unexpected argument: ", a, call. = FALSE)
    a <- substring(a, 3L)
    if (grepl("=", a, fixed = TRUE)) {
      kv <- strsplit(a, "=", fixed = TRUE)[[1]]
      out[[kv[1]]] <- paste(kv[-1], collapse = "=")
    } else if (i < length(args) && !startsWith(args[[i + 1L]], "--")) {
      out[[a]] <- args[[i + 1L]]
      i <- i + 1L
    } else {
      out[[a]] <- "TRUE"
    }
    i <- i + 1L
  }
  out
}

arg_num <- function(args, key, default = NA_real_) {
  v <- args[[key]]
  if (is.null(v) || identical(v, "NA")) default else as.numeric(v)
}

arg_chr <- function(args, key, default = NA_character_) {
  v <- args[[key]]
  if (is.null(v)) default else v
}

arg_nums <- function(args, key, default = NULL) {
  v <- args[[key]]
  if (is.null(v)) default else as.numeric(strsplit(v, ",", fixed = TRUE)[[1]])
}

arg_chrs <- function(args, key, default = NULL) {
  v <- args[[key]]
  if (is.null(v)) default else strsplit(v, ",", fixed = TRUE)[[1]]
}

# Result records -------------------------------------------------------------

# Stable identifier of one benchmark configuration (one grid row).
config_id <- function(workload, backend, workers, n, size, chunking, data_mode) {
  # Numbers are formatted one by one and never in scientific notation: a double
  # 1e5 from grid.csv and an integer 100000 from the command line must give the
  # same id ("n100000"), or run_all.R cannot find the rows run_one.R wrote.
  num <- function(x) {
    vapply(x, function(v) {
      if (is.na(v)) "NA" else format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    }, character(1), USE.NAMES = FALSE)
  }
  paste(workload, backend, paste0("w", num(workers)), paste0("n", num(n)),
        paste0("s", num(size)), chunking, data_mode, sep = "_")
}

# Columns of raw.csv, in order. Every writer goes through append_csv() with
# these columns, so rows written by run_one.R (results) and run_all.R
# (failed processes) always line up.
raw_cols <- c(
  "run_id", "config_id", "host", "timestamp", "workload", "backend", "family",
  "workers", "n", "size", "chunking", "data_mode", "compiled", "rep",
  "elapsed_s", "setup_s", "warmup_s", "teardown_s", "share_s", "ok",
  "loadavg_1m", "baseline_rss_mb", "peak_rss_mb", "baseline_pss_mb", "peak_pss_mb",
  "t0", "t1", "error"
)

# Append rows to a CSV file, writing the header only for a new file. With
# `cols`, missing columns are filled with NA and columns are put in order.
append_csv <- function(df, path, cols = NULL) {
  if (!is.null(cols)) {
    for (col in setdiff(cols, names(df))) df[[col]] <- rep(NA, nrow(df))
    df <- df[cols]
  }
  utils::write.table(df, path, sep = ",", row.names = FALSE, qmethod = "double",
                     col.names = !file.exists(path), append = file.exists(path))
}

# 1-minute load average of the machine (other activity during a run).
loadavg_1m <- function() {
  if (file.exists("/proc/loadavg")) {
    return(as.numeric(strsplit(readLines("/proc/loadavg", n = 1L), " ")[[1]][1]))
  }
  tryCatch({
    x <- trimws(gsub("[{}]", "", system("sysctl -n vm.loadavg", intern = TRUE)))
    as.numeric(strsplit(x, " +")[[1]][1])
  }, error = function(e) NA_real_, warning = function(w) NA_real_)
}

# Correctness ----------------------------------------------------------------

# A cheap fingerprint of a result: number of values and their sum. Enough to
# catch dropped, duplicated, reordered-with-loss or wrong results, without
# storing large reference objects.
result_checksum <- function(res) {
  v <- unlist(res, use.names = FALSE)
  c(length = length(v), sum = sum(as.numeric(v)))
}

checksum_ok <- function(got, ref) {
  isTRUE(got[["length"]] == ref[["length"]]) &&
    isTRUE(abs(got[["sum"]] - ref[["sum"]]) <= 1e-9 * max(1, abs(ref[["sum"]])))
}

# Memory sampler ---------------------------------------------------------------
#
# A background R process samples, every `interval` seconds, the summed RSS
# (and, on Linux, PSS) of the benchmark's R processes, and appends one line
# per sample to `timeline_file`.
#
# "The benchmark's R processes" are the R processes of the same user that
# were created no earlier than the main (run_one.R) process, plus the main
# process itself, minus the sampler. This catches every kind of worker
# (forked children, PSOCK nodes, mirai daemons, mizu workers, callr
# processes) whoever their parent is (daemons are often re-parented to
# init), while ignoring older R sessions and other jobs on a shared node.
#
# RSS double-counts shared pages (fork copy-on-write pages, mori shared
# memory), so on Linux PSS is the fairer metric.

start_sampler <- function(timeline_file, interval = 0.1, main_pid = Sys.getpid()) {
  callr::r_bg(
    function(timeline_file, interval, main_pid) {
      me <- Sys.getpid()
      main <- ps::ps_handle(main_pid)
      user <- ps::ps_username(main)
      since <- ps::ps_create_time(main) - 1
      is_r <- function(name) name %in% c("R", "Rscript", "R.exe", "Rterm.exe")
      cat("time,n_procs,rss_mb,pss_mb\n", file = timeline_file)
      repeat {
        if (!ps::ps_is_running(main)) break
        procs <- tryCatch(ps::ps(user = user, after = since), error = function(e) NULL)
        if (!is.null(procs)) {
          procs <- procs[is_r(procs$name) & procs$pid != me, , drop = FALSE]
          rss <- sum(procs$rss, na.rm = TRUE) / 1024^2
          pss <- NA_real_
          if (Sys.info()[["sysname"]] == "Linux") {
            pss <- sum(vapply(procs$ps_handle, function(h) {
              tryCatch(ps::ps_memory_full_info(h)[["pss"]], error = function(e) 0)
            }, numeric(1))) / 1024^2
          }
          cat(
            sprintf("%.4f,%d,%.1f,%.1f\n", as.numeric(Sys.time()), nrow(procs), rss, pss),
            file = timeline_file,
            append = TRUE
          )
        }
        Sys.sleep(interval)
      }
    },
    args = list(timeline_file = timeline_file, interval = interval, main_pid = main_pid),
    supervise = TRUE
  )
}

stop_sampler <- function(proc) {
  if (proc$is_alive()) proc$kill()
  invisible()
}

read_timeline <- function(timeline_file) {
  tl <- if (file.exists(timeline_file)) {
    tryCatch(utils::read.csv(timeline_file), error = function(e) NULL)
  }
  if (is.null(tl) || nrow(tl) == 0L) {
    tl <- data.frame(time = numeric(), n_procs = integer(), rss_mb = numeric(), pss_mb = numeric())
  }
  tl
}

# Peak memory within [t0, t1] (widened by one sampling interval on each side
# so that short runs still see at least one sample).
window_peak <- function(tl, t0, t1, interval, col) {
  if (is.na(t0) || is.na(t1)) return(NA_real_)
  in_win <- tl$time >= t0 - interval & tl$time <= t1 + interval
  vals <- tl[[col]][in_win]
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L) NA_real_ else max(vals)
}

# Environment ------------------------------------------------------------------

hardware_info <- function() {
  sys <- Sys.info()[["sysname"]]
  cpu <- switch(
    sys,
    Darwin = tryCatch(
      paste(system("sysctl -n machdep.cpu.brand_string", intern = TRUE), collapse = " "),
      error = function(e) NA_character_
    ),
    Linux = tryCatch({
      x <- grep("^model name", readLines("/proc/cpuinfo"), value = TRUE)
      sub("^model name\\s*:\\s*", "", x[1])
    }, error = function(e) NA_character_),
    NA_character_
  )
  mem <- tryCatch(ps::ps_system_memory()[["total"]] / 1024^3, error = function(e) NA_real_)
  list(
    host = sys_host(),
    os = paste(sys, Sys.info()[["release"]]),
    cpu = cpu,
    logical_cores = parallel::detectCores(logical = TRUE),
    physical_cores = parallel::detectCores(logical = FALSE),
    available_cores = unname(parallelly::availableCores()),
    memory_gb = round(mem, 1),
    r_version = R.version.string
  )
}

sys_host <- function() Sys.info()[["nodename"]]
