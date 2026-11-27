# Memory profiling

`profile-memory.R` measures the memory needed by the **installed package** for
different sample counts, iteration counts, and time horizons. It does not compare
against old source code or mock the simulation/RTMB calculations.

## Prepare an object

Save a configured `om` object using `saveRDS(object, "model.rds")`, or use an RDS
downloaded from tab 1. Install the package version you want to measure, including
RTMB and its other dependencies. Local source edits must be installed before they
can be profiled.

The profiler uses your object's ages, biological distributions, settings, harvest
function and reference points. `pdyn()` needs an object ready for projection;
`shape()` and `rp()` need valid parameters for estimation. Operations are measured
independently from the same saved object: a shape run does not prepare the input
for a later projection run.

## Run a dimension grid

From the repository root:

```sh
Rscript pstom/tests/profile-memory.R \
  --object=/path/to/model.rds \
  --samples=1,10,50 \
  --iterations=1,10,100 \
  --time=50,100,500 \
  --operations=pdyn,shape \
  --output=generated-artifacts/memory-profile.csv
```

Every combination is measured in a **fresh R process**, sequentially, to prevent
earlier runs from contaminating later peak-memory measurements. This example
runs 162 cases. Start with small dimensions; large grids can exhaust RAM or take
a long time. The profiler never reduces the dimensions you request.

Additional options:

- `--operations=pdyn`, `shape`, `rp`, or a comma-separated combination.
  Projection helpers in `dot-pdyn.R` are exercised by the real package operations,
  rather than through a separate synthetic helper benchmark.
- `--stochastic=true,false` measures both requested modes (default: `true`).
- `--safe=true,false` measures both shape modes (default: `true`). Use `false`
  only when sampled maturity/selectivity integer ages and tape structure stay
  fixed; a completed profile does not prove scientific validity.
- `--depletion=0.6` sets the target used for shape estimation.
- `--seed=1` sets the reproducible seed before sample resizing and execution.
- `--package=pstom` selects the installed package namespace.
- `--help` shows usage and all default dimensions.

Sample resizing uses the package's real `samples<-` function. Increasing samples
on an initialised object may resample stored reference points according to that
function's behaviour; the profiler does not independently re-estimate them.

## Read the results

The CSV is updated after every case and is not overwritten if it already exists.
It contains requested dimensions and modes, package/R versions, age count, and:

| Column | Meaning |
| --- | --- |
| `peak_rss_mib` | Linux process high-water resident memory, including R, package loading, the input object, setup, and native RTMB allocations. |
| `baseline_rss_mib` | Resident memory just before the measured operation and heap reset. |
| `peak_r_heap_mib` | Sum of R's node/vector heap maxima since the pre-operation reset; excludes native allocations and is not process RAM. The two heap maxima need not occur simultaneously. |
| `elapsed_seconds` | Time for the requested function, excluding package loading, sample resizing, and end-of-call memory reporting. |
| `effective_stochastic`, `effective_iterations`, `effective_time` | Settings returned by the package, so any adjustment such as disabling stochastic dynamics with zero CVs is visible. |
| `status`, `error` | Successful completion, a reported R error, or a worker failure. |

All memory figures use MiB (1,048,576 bytes). Process RSS is reported as `NA` on
systems without Linux `/proc/self/status`; R heap measurements remain available.
The process peak includes setup: it is **not** an incremental allocation count
and subtracting baseline RSS does not isolate a function's exact memory usage.
For projections, `time` is passed to the package as its scalar time-horizon
argument; `effective_time` reports the resulting number of stored time points.

Failed cases stay in the CSV. If the operating system kills a worker (for example,
for running out of memory), no peak is invented; the row records a worker failure.
If the parent process is killed too, already-written rows remain on disk.

There are no memory pass/fail thresholds and no old-version comparisons. These
profiles describe the supplied model, dimensions and machine—not a universal RAM
requirement or a correctness test for the scientific results.
