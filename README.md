# r-parallel-test

Benchmarks of R parallel backends: base `parallel`, the futureverse, mirai,
purrr's `in_parallel()` and mizu, on six workloads, with `mori::share()` as a
shared-memory option for passing data. The results are written up in a blog
post ([English](blog/r-parallel-en.qmd), [中文](blog/r-parallel-zh.qmd)).

## Repository layout

```
.
├── run_all.R            run the whole benchmark grid
├── run_one.R            run one configuration in a fresh R process
├── R/
│   ├── workloads.R      the six workloads
│   ├── backends.R       one runner per parallel backend
│   ├── measure.R        timing, memory sampling, argument parsing
│   └── config.R         the smoke and full profiles
├── tools/
│   ├── setup_local.R    worker startup cost on the local machine
│   ├── pitfalls.R       the two byte-compilation pitfalls from the post
│   └── sysinfo.sh       snapshot of the machine configuration
├── analysis.qmd         full report for one results directory
├── blog/                the blog post (Quarto), English and Chinese
├── results/
│   ├── server/          the full run used in the post (Slurm node, 36 cores)
│   └── setup-local/     worker startup times on a MacBook Air M5
├── rproj.toml           project dependencies (rig)
└── rproj.lock           locked package versions
```

## Setup

The project is managed with [rig](https://github.com/r-lib/rig) projects
(`rproj.toml` / `rproj.lock`). With rig ≥ 0.12 and R ≥ 4.6:

```bash
rig proj sync      # installs the locked package versions into .rvenv/lib
```

## Running

```bash
rig run run_all.R --profile smoke              # quick end-to-end check (~5 min)
rig run run_all.R --profile full --dry-run     # show the grid without running it
rig run run_all.R --profile full               # the real benchmark
```

Useful options of `run_all.R`:

| option                          | meaning                                                 |
| ------------------------------- | ------------------------------------------------------- |
| `--main-workers 8`              | workers for the fixed-size comparisons (W1, W2, W5, W6) |
| `--sweep 1,2,4,8,16`            | worker counts for the scaling runs (W3, W4)             |
| `--workloads tiny,heavy`        | run a subset of workloads                               |
| `--backends mirai_map,mizu_map` | run a subset of backends                                |
| `--cooldown 10`                 | seconds to pause between runs                           |
| `--compile false`               | do not byte-compile task functions                      |
| `--out-dir results/x`           | output directory                                        |
| `--resume`                      | continue an interrupted run in `--out-dir`              |

Run a single configuration with `run_one.R` (see its header for options):

```bash
rig run run_one.R --workload heavy --backend mirai_map --workers 4 --n 16 --reps 3
```

## Output

Each run writes `results/<profile>-<host>-<timestamp>/` (or `--out-dir`):

- `raw.csv`: one row per repetition, with timings, correctness (`ok`), and
  memory
- `runs.csv`: one row per configuration attempt
- `completeness.txt`: expected vs. recorded configurations and repetitions
- `grid.csv`, `settings.csv`: the planned configurations and run settings
- `environment.txt`: hardware, `sessionInfo()`, package versions
- `system-*.txt`: `tools/sysinfo.sh` snapshots at start and end
- `timelines/`: memory timeline of every configuration
- `run.log`: the output of every `run_one.R` process

`results/server/` keeps only the files used by the report and the post.
Check the system snapshots for host names and paths before publishing your
own results.

Render the report for a results directory, and the blog post:

```bash
quarto render analysis.qmd -P results_dir:results/server
quarto render blog/r-parallel-en.qmd
```

## Workloads

| id  | name         | what it measures                                                                      |
| --- | ------------ | ------------------------------------------------------------------------------------- |
| W1  | `tiny`       | 10³–10⁵ trivial tasks (`x + 1`): per-task overhead                                    |
| W2  | `sleep`      | 10 ms `Sys.sleep()` tasks: scheduling overhead without CPU contention                 |
| W3  | `heavy`      | ~1 s pure-R CPU tasks, worker sweep: throughput and scaling                           |
| W4  | `unbalanced` | heavy-tailed task durations, longest last: load balancing                             |
| W5  | `data`       | every task reads a 100 MB / 1 GB data frame: transfer cost, plain vs. `mori::share()` |
| W6  | `result`     | every task returns 1 MB: result transfer cost                                         |

## Backends

`sequential` (lapply), `mclapply` (fork), `psock` and `psock_mirai`
(`parallel::parLapply()` on a PSOCK / `type = "MIRAI"` cluster),
`future_multisession`, `future_multicore`, `future_mirai`, `future_callr`
(`future.apply::future_lapply()`), `furrr_multisession`
(`furrr::future_map()`), `mirai_map` and `mirai_map_nodisp` (with and without
dispatcher), `purrr_in_parallel`, `mizu_map`. See `R/backends.R`.
