# Classify movement phases over a grid of parameter values

Runs
[`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
[`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md)
and
[`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
for every combination of the parameter values given in `grid`, and
summarises how the classification changes. It helps to calibrate the
parameters and to find the individuals and periods whose classification
depends on them.

## Usage

``` r
sweep.disperseR(
  data,
  grid,
  ids = "ID",
  time.col = "time",
  state.col = "state",
  verbose = TRUE
)
```

## Arguments

- data:

  A data.frame or an object of class `disperseR` with locations and HMM
  states, as used by
  [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md).

- grid:

  Named list of parameter values. See Details.

- ids:

  Character. Name of the column with individual identifiers. Default is
  "ID".

- time.col:

  Character. Name of the POSIXct time column. Default is "time".

- state.col:

  Character. Name of the column with HMM states. Default is "state".

- verbose:

  Logical. If `TRUE`, reports progress. Default is `TRUE`.

## Value

An object of class `disperseR_sweep`, a list with:

- runs:

  One row per combination: the parameter values, the number of phases of
  each type (all individuals), `agreement` (proportion of locations that
  receive their modal phase), `n_warnings` and `error`.

- counts:

  Number of phases and of locations per run, individual and phase.

- locations:

  One row per location: `modal_phase`, `stability` and `stability_arp`.

- individuals:

  Mean and minimum stability per individual.

- phases:

  Matrix with the phase of each location (rows, as in `locations`) in
  each run (columns).

- settings:

  The column names used.

## Details

`grid` is a named list of values. Its names must be among:

- `epsilon`, `delta.days`, `pct.state1` (required), `minPts` and
  `delta.method`, passed to
  [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md).
  `epsilon` must be numeric (one value for all individuals in each run).

- `thres` (required, in seconds), passed to
  [`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md).

- `establish.days` and `arp.links`, passed to
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md).
  A value of `NA` in `establish.days` means no establishment
  (`establish = FALSE`).

Arguments not in `grid` take the defaults of those functions.

For each location, the *modal phase* is the phase it receives most often
across runs, and its *stability* is the proportion of runs that give it
that phase. `stability_arp` does the same with the simpler distinction
between ARP and movement. Low stability shows where the classification
depends on the parameters.

Warnings of the individual runs (for example, individuals without ARPs)
are not printed; their number is stored in `runs$n_warnings`. Runs that
fail are recorded in `runs$error`.

## See also

[`plot.disperseR_sweep()`](https://cherraiz.github.io/disperseR/reference/plot.disperseR_sweep.md)
to plot the results.

## Examples

``` r
eps <- get.epsilon(sim_states)
#> Computing a global threshold using all data combined.
sw <- sweep.disperseR(sim_states,
                      grid = list(epsilon = eps,
                                  delta.days = c(1, 2, 3),
                                  pct.state1 = 0.2,
                                  thres = c(12, 24, 48) * 3600),
                      verbose = FALSE)
sw
#> <disperseR_sweep>
#>   Runs: 9 | Individuals: 5 | Locations: 3788 
#>   Parameters varied: delta.days, thres 
#>   Stability per individual (proportion of runs giving the modal phase):
#>   ID mean_stability min_stability mean_stability_arp
#>  F02          0.933         0.667              0.933
#>  F04          0.994         0.667              0.994
#>  F05          0.835         0.667              0.940
#>  M01          0.979         0.667              0.979
#>  M03          1.000         1.000              1.000
sw$runs
#>   run  epsilon delta.days pct.state1  thres ARP Type 0 Type 1 Type 2 Type 3
#> 1   1 238.4065          1        0.2  43200  19      5      5      8      1
#> 2   2 238.4065          2        0.2  43200  16      5      5      5      1
#> 3   3 238.4065          3        0.2  43200  15      5      5      4      1
#> 4   4 238.4065          1        0.2  86400  16      5      3      7      1
#> 5   5 238.4065          2        0.2  86400  14      5      3      5      1
#> 6   6 238.4065          3        0.2  86400  13      5      3      4      1
#> 7   7 238.4065          1        0.2 172800  13      5      3      4      1
#> 8   8 238.4065          2        0.2 172800  12      5      3      3      1
#> 9   9 238.4065          3        0.2 172800  13      5      3      4      1
#>   Type 2 or Type 1 agreement n_warnings error
#> 1                1 0.9107709          0  <NA>
#> 2                1 0.9897043          0  <NA>
#> 3                1 0.9706969          0  <NA>
#> 4                1 0.9152587          0  <NA>
#> 5                1 1.0000000          0  <NA>
#> 6                1 0.9809926          0  <NA>
#> 7                1 0.8901795          0  <NA>
#> 8                1 0.9815206          0  <NA>
#> 9                1 0.9809926          0  <NA>
plot(sw, param = "thres")

plot(sw, type = "stability")


# Rerun the workflow with the values of one run
p <- sw$runs[sw$runs$run == 5, ]
mov <- class.mov(link.arp(get.arp(sim_states, epsilon = p$epsilon,
                                  delta.days = p$delta.days, pct.state1 = p$pct.state1),
                          thres = p$thres))
```
