# Changelog

## disperseR 0.2.0

### New features

- [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md)
  gains `delta.method`. With `"presence"`, `delta.days` is compared with
  the time actually spent inside each cluster (the sum of the intervals
  between consecutive locations that both belong to it), instead of the
  duration from its first to its last location (`"duration"`, the
  default, as in 0.1.0). This avoids that a place crossed twice, several
  days apart, becomes an area-restricted phase.
- The cluster summaries of
  [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md)
  include the new column `presence_days`.
- New
  [`sweep.disperseR()`](https://cherraiz.github.io/disperseR/reference/sweep.disperseR.md):
  runs
  [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
  [`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md)
  and
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
  over a grid of argument values and returns, for each location, its
  modal phase and its stability (the proportion of combinations that
  give that phase). Its
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method shows
  the number of phases against each argument and the periods whose
  classification depends on the arguments.
- New
  [`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md):
  corrects the classification by hand (set locations as ARP or not ARP,
  merge or split areas, or force a phase) and classifies the movements
  again, so the phases that depend on a corrected area are updated. The
  automatic phase is kept in `phase_auto`, and the corrections in
  `$edits`, which can be applied again to another classification.
- New
  [`review.disperseR()`](https://cherraiz.github.io/disperseR/reference/review.disperseR.md):
  interactive window (needs `shiny` and `plotly`) with the map and the
  timeline of each individual, which can be zoomed with the mouse wheel,
  to select locations, phases or areas with the mouse and correct them
  with
  [`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md).
  To help decide, it also shows the net squared displacement (NSD) on
  the same time axis, tables of the phases and of the areas (duration,
  presence, visits), and, on request, the variogram of the selected
  locations. A website article shows how to use it.
- [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
  [`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md)
  and
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
  store the arguments used in `$params`.
- [`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md)
  respects the corrections made with
  [`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md),
  and
  [`transfer.disperseR()`](https://cherraiz.github.io/disperseR/reference/transfer.disperseR.md)
  also transfers `phase_auto` and `edited`.
- The vignette has three new sections: “Duration or presence”,
  “Calibrating several arguments at once” and “Correcting the
  classification by hand”.

### Breaking changes

- The phase `"Type 2 or Type 1"` is now called `"Undetermined"`. It is
  given when the track ends while the animal is moving, so the
  destination is unknown, and the movement could be a loop (Type 1), an
  expansion (Type 2) or an internal transit (Type 3).

### Other changes

- The vignette and the website article describe more precisely when
  manual corrections are needed: one set of arguments usually classifies
  well a dataset of well-sampled individuals that behave in similar
  ways, and the tracks that may remain misclassified are those of
  individuals that behave differently or have many gaps or short
  monitoring periods.

- Fridolin Zimmermann and Sarah Bauduin added as authors.

- Package website: <https://cherraiz.github.io/disperseR/>.

## disperseR 0.1.0

CRAN release: 2026-11-28

- Initial CRAN release.
- Workflow to classify movement phases:
  [`divide.track.by.gap()`](https://cherraiz.github.io/disperseR/reference/divide.track.by.gap.md),
  [`resample.ctmm()`](https://cherraiz.github.io/disperseR/reference/resample.ctmm.md),
  [`fitHMM.wrap()`](https://cherraiz.github.io/disperseR/reference/fitHMM.wrap.md),
  [`get.epsilon()`](https://cherraiz.github.io/disperseR/reference/get.epsilon.md),
  [`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
  [`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md),
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
  and
  [`transfer.disperseR()`](https://cherraiz.github.io/disperseR/reference/transfer.disperseR.md).
- Plots:
  [`draw.step.densities()`](https://cherraiz.github.io/disperseR/reference/draw.step.densities.md),
  [`draw.linked.clusters()`](https://cherraiz.github.io/disperseR/reference/draw.linked.clusters.md),
  [`draw.track()`](https://cherraiz.github.io/disperseR/reference/draw.track.md)
  and
  [`draw.timeline()`](https://cherraiz.github.io/disperseR/reference/draw.timeline.md).
- [`phase.summary()`](https://cherraiz.github.io/disperseR/reference/phase.summary.md)
  builds a table with one row per movement phase, and
  [`print()`](https://rdrr.io/r/base/print.html) gives a short summary
  of `disperseR` objects.
- Simulated example data: `sim_tracks` and `sim_states`.
- Vignette
  [`vignette("disperseR")`](https://cherraiz.github.io/disperseR/articles/disperseR.md):
  full workflow and sensitivity of the classification to the main
  arguments.
