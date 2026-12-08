## Update

This is an update of disperseR (0.1.0 -> 0.2.0). In this version:

* `get.arp()` has a new argument, `delta.method`, to measure the time of each
  cluster as its duration (default, as in 0.1.0) or as the time spent inside it.
  Results with the default settings are unchanged.
* New function `sweep.disperseR()` (with print and plot methods) to explore the
  classification over a grid of argument values.
* New function `reclass.disperseR()` to correct the classification by hand, and
  `review.disperseR()`, an interactive 'shiny' window to make the same
  corrections with the mouse ('shiny' and 'plotly' are in Suggests; the
  examples run only in interactive sessions).
* Two co-authors have been added to Authors@R.
* The vignette documents the new option.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local macOS (aarch64), R 4.5.0
* win-builder, R-devel

## Reverse dependencies

There are no reverse dependencies.
