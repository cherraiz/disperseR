# Review and correct the classification interactively

Opens an interactive window (in the RStudio viewer or in the web
browser) with the map and the timeline of each individual, coloured by
phase. Locations, phase segments or whole areas can be selected with the
mouse and corrected; after each correction the movements are classified
again with
[`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md),
so the map and the timeline show the updated phases at once. When the
window is closed with *Done*, the corrected object is returned, with all
the corrections in `$edits`.

## Usage

``` r
review.disperseR(data, ids = NULL, viewer = "pane")
```

## Arguments

- data:

  An object of class `disperseR` returned by
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
  or
  [`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md),
  with `x` and `y` coordinates.

- ids:

  Optional vector of individuals to review. Default is all.

- viewer:

  Character. Where to open the window: `"pane"` (RStudio viewer pane,
  the default), `"window"` (a separate RStudio window) or `"browser"`.

## Value

The corrected `disperseR` object (or `data` unchanged if the window is
closed with *Cancel*).

## Details

**Navigating.** The map and the timeline are interactive: the mouse
wheel zooms in and out, a double click returns to the whole track, and
the toolbar above each plot offers pan, box and lasso selection.
Hovering over a location shows its time and phase.

**Information to decide.** Below the timeline, the net squared
displacement (NSD) from the first location of the individual is shown on
the same time axis: a plateau corresponds to a stay in an area, a rise
to a movement away, and a rise followed by a return to a loop.
Coordinates are assumed to be in metres, so the NSD is in km\\^2\\. The
tabs below show the phases (with their areas, duration, number of
locations and displacement), the areas (first and last location,
duration, presence as in
[`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
number of visits and of locations), the corrections made, and, on
request, the variogram of the selected locations: if the semi-variance
levels off, the animal stays in an area (range residency); if it keeps
increasing, it is moving away.

**Selecting.** With *Locations*, drag a box (or a lasso) on the map, or
a time window on the timeline, or click a single location. With *Phase
segment*, click a location to select the whole phase it belongs to (for
example a movement). With *Whole area*, click an ARP location to select
all the locations of that area.

**Correcting.** The corrections are those of
[`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md):
*Not ARP*, *New ARP area*, *Join to area* (the selection becomes part of
an existing area), *Merge two areas* (chosen from the lists, no
selection needed) and *Set phase*. A selection made of several separate
periods produces one correction per period. *Undo* removes the last
correction.

The corrections are stored in `$edits` of the returned object, so they
can be saved (for example with
[`write.csv()`](https://rdrr.io/r/utils/write.table.html)) and applied
again with
[`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md).
This function needs the packages shiny and plotly.

## See also

[`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md),
[`sweep.disperseR()`](https://cherraiz.github.io/disperseR/reference/sweep.disperseR.md).

## Examples

``` r
if (interactive() && requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("plotly", quietly = TRUE)) {
  eps <- get.epsilon(sim_states)
  arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
  mov <- class.mov(link.arp(arp, thres = 24 * 3600))
  mov_ed <- review.disperseR(mov)
  mov_ed$edits
}
```
