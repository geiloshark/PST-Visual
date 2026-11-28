# Lower-memory and faster workflows

The optimisations preserve simulation dimensions and statistical settings; they
do not reduce life-history samples, stochastic iterations, or time horizons.

## Extract only the data you need

`numbers()`, `diagnostics()`, `pst()` and `objectives()` still return their usual
tables by default. For large simulations, filter **before** table expansion:

```r
# First two life-history samples, first stochastic iteration, selected times.
numbers(result, samples = 1:2, iterations = 1, time = c(0, 10))

# Keep arrays instead of building long tables.
numbers(result, raw = TRUE)
diagnostics(result, raw = TRUE, samples = 1)
pst(result, raw = TRUE, time = c(0, 10))
objectives(result, raw = TRUE, samples = 1:2)
```

`samples` and `iterations` are positive integer positions. `time` selects actual
stored time values, in their stored order; use values present in the object.
Captures and harvest-rate diagnostics have one fewer time point than depletion.
As before, diagnostics and objectives return named lists, now containing arrays
when `raw = TRUE`. Singleton dimensions are retained. Objectives have no
iteration axis.

## Plot without expanding all trajectories

`dynplot()` computes means and the four interval quantiles directly from each
time slice, pooled over life-history samples and stochastic iterations. Only
those summaries are passed to ggplot, instead of a table with a row per
sample × iteration × time.

The plotted means, central 75%/95% intervals and missing/non-finite-value handling
are retained. The returned plot's `data` is now a summary table: code that adds
layers expecting individual trajectories must obtain those separately.

## Extract life-history values without a projection

When stored projection values are available, `values(object)` returns them as
before. Otherwise it uses the object's per-sample seeds to sample parameters
and calculate `beq`/`bstar` with the same routines used by `pdyn()`.

This does not allocate trajectory or diagnostic arrays, simulate process error,
or run an initial-depletion/equilibrium spin-up. `stochastic` and `iterations`
are accepted for compatibility but do not affect life-history sampling.
`use_rmax = TRUE` is the default for derived birth rates when values are absent.
Existing stored values are not recomputed by these arguments.

## Reference points and parameter loading

- `rp()` uses each projection summary once for both captures and depletion.
- `rp()` and `spf()` use one row of process-error inputs for deterministic
  calculations. Stochastic calculations retain their full iteration dimension.
- `load_pars()` still draws all 10,000 life-history combinations in the same
  order. Identical combinations reuse deterministic growth-rate root solutions
  within that call. At most 256 roots are cached; continuous distributions do
  not create an unbounded cache. Inputs are keyed exactly, without rounding.
- `lambda(log = TRUE)` does not construct an unused lambda distribution.

None of these changes makes tape reuse safe when integer maturity/selectivity
ages vary. Keep the existing `shape(safe = TRUE)` default in that case.

See [memory profiling](tests/README.md) for measuring the installed package's
actual memory requirements across different dimensions.
