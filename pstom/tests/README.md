# Memory optimisation checks

These standalone R scripts check that memory-saving changes preserve simulation
behaviour, array dimensions, and shape-estimation resource handling. Most are
**regression tests, not measurements of total memory use**. The separate benchmark
measures memory for one specific calculation.

Run the commands below from the repository root. The scripts source package
functions directly and use small fixtures or mocks, so they do not require
installing `pstom` or RTMB. A failed assertion stops the script with an error;
successful regression checks print a `Passed ...` message.

## `pdyn-memory.R`: projection storage and results

```sh
Rscript pstom/tests/pdyn-memory.R
```

Exercises eight combinations of life-history sample count, projection iteration
count, and deterministic/stochastic dynamics using fixed seeds. It checks that:

- Returned population totals have the expected sample × iteration × time shape.
- Totals are finite and consistent with depletion diagnostics.
- The default harvest function still works after the simulation returns,
  including its dependence on the simulation environment.

With an original source file supplied, it also compares population totals,
diagnostics, PST calculations, values, and objectives against that implementation.
The printed GiB comparison is a **calculated size of the main numbers array**,
not measured process memory; the large illustrative arrays are never allocated.

## `dot-pdyn-memory.R`: numerical dynamics and streamed summaries

```sh
Rscript pstom/tests/dot-pdyn-memory.R
```

Exercises the four projection helpers and two summary functions across different
age counts, time horizons, and harvest rates. Additional checks cover scalar
survivorship, unequal process-error trajectories, single iterations, and two-age
populations. These cases help catch dimension dropping and incorrect averaging
when summaries are calculated one trajectory at a time instead of retaining all
trajectories.

When an original source file is supplied, numerical outputs are compared with
`all.equal()` at tolerance `1e-12`. `AD()` is replaced with the identity function:
this checks numerical recurrences, **not RTMB tapes or derivatives**.

### Optional comparisons with pre-optimisation code

Keep copies of the original files outside the current package source, then run
(replace the example paths with those copies):

```sh
PSTOM_PDYN_REFERENCE=/path/to/original/pdyn.R Rscript pstom/tests/pdyn-memory.R
PSTOM_DOT_PDYN_REFERENCE=/path/to/original/dot-pdyn.R Rscript pstom/tests/dot-pdyn-memory.R
```

Use a compatible baseline with the same interfaces and scientific behaviour.
Without these variables, the scripts still check their built-in assertions,
but do not establish equivalence to an earlier implementation.

## `shape-memory.R`: tape lifecycle and safe-mode handling

```sh
Rscript pstom/tests/shape-memory.R
```

Runs 12 combinations of deterministic/stochastic estimation, `safe = TRUE/FALSE`,
and life-history sample counts of 1, 3, and 20. It checks that:

- Deterministic bootstrap objectives receive only one process-error row.
- Stochastic objectives receive the full requested iteration count.
- All four old tape references are removed before explicit garbage collection
  and replacement.
- Safe mode recompiles for each sample; reuse mode refreshes numerical inputs
  between samples.

RTMB compilation, optimisation, and garbage collection are mocked. The test checks
call order, dimensions, and reference cleanup—not actual native-memory release,
derivatives, convergence, or scientific accuracy of estimated shape values.
Maturity and selectivity ages are fixed in these fixtures; passing does not imply
that `safe = FALSE` is valid when those structural inputs change.

## `benchmark-dot-pdyn.R`: isolated summary-memory measurement

```sh
Rscript pstom/tests/benchmark-dot-pdyn.R
PSTOM_DOT_PDYN_SOURCE=/path/to/original/dot-pdyn.R Rscript pstom/tests/benchmark-dot-pdyn.R
```

Run each implementation in a **separate R process** for a meaningful comparison.
The benchmark uses 31 ages, 1,000 time steps, and 200 iterations, replacing the
projection helper with a precomputed trajectory to isolate `.ff2()` aggregation.
It reports peak process RSS on Linux, peak R vector-heap use, elapsed time, and a
short result summary. Process RSS includes R and fixture overhead.

This is not a full simulation or native RTMB benchmark, and it has no pass/fail
memory threshold. Real workloads can have different memory requirements.
