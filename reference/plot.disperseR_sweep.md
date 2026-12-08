# Plot the results of a parameter sweep

Plots the output of
[`sweep.disperseR()`](https://cherraiz.github.io/disperseR/reference/sweep.disperseR.md).
`type = "counts"` shows the number of phases of each type against the
values of one parameter: the line is the median over the values of the
other parameters, and the band (or bar) their range. Plateaus indicate
ranges where the result does not depend on that parameter.
`type = "stability"` shows the modal phase of each location over time,
with transparency proportional to its stability: faded periods depend on
the parameters and deserve a closer look.

## Usage

``` r
# S3 method for class 'disperseR_sweep'
plot(
  x,
  type = "counts",
  param = NULL,
  phases = c("ARP", "Type 1", "Type 2", "Type 3"),
  ids = NULL,
  ...
)
```

## Arguments

- x:

  An object of class `disperseR_sweep`.

- type:

  Character. `"counts"` (default) or `"stability"`.

- param:

  Character. Parameter for the x axis when `type = "counts"`. Defaults
  to the first parameter with more than one value.

- phases:

  Character vector. Phases shown when `type = "counts"`.

- ids:

  Optional vector of individuals to show.

- ...:

  Not used.

## Value

A `ggplot` object.

## Examples

``` r
eps <- get.epsilon(sim_states)
#> Computing a global threshold using all data combined.
sw <- sweep.disperseR(sim_states,
                      grid = list(epsilon = eps * c(0.5, 1, 2), delta.days = 2,
                                  pct.state1 = 0.2, thres = 24 * 3600),
                      verbose = FALSE)
plot(sw)

plot(sw, type = "stability", ids = c("M01", "F05"))
```
