# disperseR 0.2.0

## New features

* `get.arp()` gains `delta.method`. With `"presence"`, `delta.days` is compared
  with the time actually spent inside each cluster (the sum of the intervals
  between consecutive locations that both belong to it), instead of the
  duration from its first to its last location (`"duration"`, the default, as
  in 0.1.0). This avoids that a place crossed twice, several days apart,
  becomes an area-restricted phase.
* The cluster summaries of `get.arp()` include the new column `presence_days`.
* New `sweep.disperseR()`: runs `get.arp()`, `link.arp()` and `class.mov()` over a
  grid of argument values and returns, for each location, its modal phase and
  its stability (the proportion of combinations that give that phase). Its
  `plot()` method shows the number of phases against each argument and the
  periods whose classification depends on the arguments.
* `get.arp()`, `link.arp()` and `class.mov()` store the arguments used in
  `$params`.
* The vignette has two new sections: "Duration or presence" and "Calibrating
  several arguments at once".

## Other changes

* Fridolin Zimmermann and Sarah Bauduin added as authors.
* Package website: <https://cherraiz.github.io/disperseR/>.

# disperseR 0.1.0

* Initial CRAN release.
* Workflow to classify movement phases: `divide.track.by.gap()`,
  `resample.ctmm()`, `fitHMM.wrap()`, `get.epsilon()`, `get.arp()`,
  `link.arp()`, `class.mov()` and `transfer.disperseR()`.
* Plots: `draw.step.densities()`, `draw.linked.clusters()`, `draw.track()` and
  `draw.timeline()`.
* `phase.summary()` builds a table with one row per movement phase, and
  `print()` gives a short summary of `disperseR` objects.
* Simulated example data: `sim_tracks` and `sim_states`.
* Vignette `vignette("disperseR")`: full workflow and sensitivity of the
  classification to the main arguments.
