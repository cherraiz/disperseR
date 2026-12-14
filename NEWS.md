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
* New `reclass.disperseR()`: corrects the classification by hand (set
  locations as ARP or not ARP, merge or split areas, or force a phase) and
  classifies the movements again, so the phases that depend on a corrected area
  are updated. The automatic phase is kept in `phase_auto`, and the corrections
  in `$edits`, which can be applied again to another classification.
* New `review.disperseR()`: interactive window (needs `shiny` and `plotly`)
  with the map and the timeline of each individual, which can be zoomed with
  the mouse wheel, to select locations, phases or areas with the mouse and
  correct them with `reclass.disperseR()`. To help decide, it also shows the
  net squared displacement (NSD) on the same time axis, tables of the phases
  and of the areas (duration, presence, visits), and, on request, the variogram
  of the selected locations. A website article shows how to use it.
* `get.arp()`, `link.arp()` and `class.mov()` store the arguments used in
  `$params`.
* `link.arp()` respects the corrections made with `reclass.disperseR()`, and
  `transfer.disperseR()` also transfers `phase_auto` and `edited`.
* The vignette has three new sections: "Duration or presence", "Calibrating
  several arguments at once" and "Correcting the classification by hand".

## Breaking changes

* The phase `"Type 2 or Type 1"` is now called `"Undetermined"`. It is given
  when the track ends while the animal is moving, so the destination is
  unknown, and the movement could be a loop (Type 1), an expansion (Type 2) or
  an internal transit (Type 3).

## Other changes

* The vignette and the website article describe more precisely when manual
  corrections are needed: one set of arguments usually classifies well a
  dataset of well-sampled individuals that behave in similar ways, and the
  tracks that may remain misclassified are those of individuals that behave
  differently or have many gaps or short monitoring periods.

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
