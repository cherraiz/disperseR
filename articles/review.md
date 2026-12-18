# Reviewing and correcting the classification

![Animation of the review window: a loop is selected, two areas are
merged, and after zooming in a rest is removed from an
area](review/review.gif)

With individuals that are well sampled and behave in similar ways, one
set of arguments, calibrated with
[`sweep.disperseR()`](https://cherraiz.github.io/disperseR/reference/sweep.disperseR.md)
(see the vignette), usually classifies the whole dataset well. Some
tracks may still be misclassified: those of individuals whose behaviour
departs from that of the rest, and those with many gaps in the
monitoring or short monitoring periods.
[`review.disperseR()`](https://cherraiz.github.io/disperseR/reference/review.disperseR.md)
opens an interactive window to check these tracks and correct them by
hand. You select locations on the map or the timeline, choose a
correction, and the movements are classified again at once, so you see
the effect of each correction on the rest of the track.

This article goes through the window with the simulated data of the
package. It needs the packages `shiny` and `plotly`.

## Try it

This code classifies the simulated data, opens the window and, after
**Done**, shows the corrections made:

``` r

library(disperseR)

# Classify the simulated data
eps <- get.epsilon(sim_states)
arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
mov <- class.mov(link.arp(arp, thres = 24 * 3600))

# Open the window in the RStudio viewer and press Done when finished
# (viewer = "browser" gives more room)
mov_ed <- review.disperseR(mov)

# Corrections made, and phases before and after them
mov_ed$edits
table(automatic = mov_ed$data$phase_auto, corrected = mov_ed$data$phase)
```

The examples below use the same data, so they can be repeated step by
step: with M01, select a loop, merge two areas and remove a rest; with
F05, turn a stopover into an area and look at its variogram.

## Opening the window

`review.disperseR(mov)` opens the window in the RStudio viewer. Use
`viewer = "window"` for a separate window or `viewer = "browser"` for
the web browser, which give more room for the map. Use `ids` to review
only some individuals.

![Review window with the controls on the left, and the map, timeline and
NSD of individual M01 coloured by phase](review/01-overview.jpg)

On the left are the individual, the way of selecting locations and the
corrections. On the right are the map of the individual, its timeline
and its net squared displacement (NSD) on the same time axis, and, below
them, tabs with the phases, the areas, the variogram of the selection
and the corrections made so far (see “Information to help decide”
below). The colours are those of the phases: ARP in dark grey, Type 0 in
blue, Type 1 in orange, Type 2 in green, Type 3 in pink and Undetermined
in light grey.

A good order of work is to start with the individuals and periods that
[`sweep.disperseR()`](https://cherraiz.github.io/disperseR/reference/sweep.disperseR.md)
found least stable (`sw$individuals` and
`plot(sw, type = "stability")`).

## Navigating

The map, the timeline and the NSD are interactive. The timeline and the
NSD share the time axis, so a zoom in one applies to the other:

- **Mouse wheel:** zoom in and out where the pointer is.
- **Double click:** back to the whole track.
- **Hover:** shows the time and the phase of each location.
- **Toolbar** (top right of each plot, when the pointer is over it):
  zoom in and out, pan, box selection, lasso selection (map only) and
  back to the whole track.

The zoom of each plot is kept while you select and correct, and is reset
when you change individual.

## Selecting

There are three ways of selecting:

- **Locations (drag or click):** drag a box (or a lasso) on the map, or
  a time window on the timeline or the NSD, or click a single location.
- **Phase segment (click):** click a location to select the whole phase
  it belongs to, for example a movement.
- **Whole area (click):** click an ARP location to select every location
  of that area, including later visits.

The selected locations are outlined in black on the map and the NSD, and
marked with a black bar above the timeline. Here, a click on the orange
segment of the timeline selects the loop of M01:

![The loop of M01 selected with one click: its locations are outlined on
the map and the NSD, and marked above the
timeline](review/02-select-segment.jpg)

## Correcting

The corrections are the same as those of
[`reclass.disperseR()`](https://cherraiz.github.io/disperseR/reference/reclass.disperseR.md):

| Correction | What it does |
|----|----|
| Not ARP | The selected locations become part of a movement. |
| New ARP area | The selected locations form a new area. On part of an existing ARP, this splits it. |
| Join to area | The selected locations become part of an existing area, chosen from the list. |
| Merge two areas | Two areas, chosen from the lists, are the same area. No selection is needed. |
| Set phase | The selected locations get the chosen phase, without reclassifying the rest. Use it only for cases the rules cannot produce. |

After **Apply**, the movements are classified again with the arguments
used before, so a correction also changes the phases that depend on it.
**Undo** removes the last correction. A comment can be added to each
correction.

### Two areas that are the same area

M01 settles in a first area, moves to a second one, makes a loop and
returns to the first one. If both areas were in fact the same home
range, **Merge two areas** joins them:

![Merge two areas chosen, with the two areas of M01 selected in the
lists](review/03-merge-setup.jpg)

The Type 2 movement to the second area and the Type 3 movement back
become loops (Type 1), because they now start and end in the same area:

![After merging, all the movements of M01 between its areas are loops
(Type 1)](review/04-merge-after.jpg)

The NSD helps to judge such a correction. Here the two areas are two
plateaus at very different levels, near 350 and 1,550 km², and the map
shows them about 20 km apart, so this merge would not be justified, and
**Undo** removes it.

### A rest that is not part of an area

With the default duration criterion of
[`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md),
a daytime rest of M01 just before reaching its second area was joined to
that area (see “Duration or presence” in the vignette). Twelve hours are
only a few pixels on the timeline of the whole track, so first zoom in
with the mouse wheel around 26 March. The NSD then shows the rest as a
short plateau below the level of the area, which is reached in the
evening. Drag over those hours; the text above **Clear selection** shows
the times selected, to check the selection before applying it:

![After zooming in, a time window dragged over 26 March on the NSD
selects the daytime rest before the arrival in the second
area](review/05-select-drag.jpg)

With **Not ARP**, they become part of the Type 2 movement, and the
arrival in the second area moves to the evening. The timeline keeps its
zoom, so the change is easy to see:

![After Not ARP, the rest is part of the Type 2
movement](review/06-not-arp-after.jpg)

### A stopover that is an area

F05 explores after its release, with several stopovers, before settling,
and its track ends while it is moving again (Undetermined). The
stopovers are plateaus of the NSD. If the first stopover is considered a
settlement, select it and apply **New ARP area**:

![The first stopover of F05 selected on the NSD, with New ARP area
chosen](review/07-select-stopover.jpg)

The exploration is then split: the movement before the stopover stays
unanchored (Type 0), and the movement after it becomes an expansion to a
new area (Type 2):

![After New ARP area, F05 has a Type 0 movement, the new area, and a
Type 2 movement](review/08-new-area-after.jpg)

## Information to help decide

Besides the map, three sources of information help to decide whether a
correction is needed.

**Net squared displacement (NSD).** The NSD is the squared distance from
the first location of the individual, in km² (coordinates are assumed to
be in metres). A plateau is a stay in an area, a rise is a movement
away, and a rise followed by a return to the same level is a loop. Two
areas at different levels are different areas, while a return to an
earlier level suggests a return to a known area (Type 1 or Type 3).

**Tables.** The *Phases* tab lists the phases of the individual, with
the areas they start and end in, their duration, number of locations and
displacement (the straight-line distance from the first to the last
location):

![Phases tab of F05 after the correction, with areas, duration,
locations and displacement of each phase](review/09-tables.jpg)

The *Areas* tab lists the areas, with their first and last location,
their duration and presence (as in
[`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md)),
the number of separate visits and the number of locations. Very short
areas, and areas visited alternately, are worth checking on the map and
the NSD:

![Areas tab of F05, with the first and last location, duration,
presence, visits and locations of each area](review/10-areas.jpg)

**Variogram.** The *Variogram* tab computes, on request, the variogram
of the selected locations: their semi-variance against the time lag
between them, per coordinate axis as in
[`ctmm::variogram()`](https://rdrr.io/pkg/ctmm/man/variogram.html). If
it levels off, the animal stays in an area (range residency); if it
keeps increasing, the animal is moving away. For the first stopover of
F05 (before the correction above), it stays below 0.015 km², that is,
movements of about a hundred metres, while for the final movement of F05
it reaches more than 20 km². With one or two days of data the variogram
is noisy, so it is a complement to the map and the NSD, not a test:

![Variogram tab with the variogram of the first stopover of
F05](review/11-variogram.jpg)

The *Corrections* tab lists all the corrections made so far, for all the
individuals:

![Corrections tab with the two corrections made in this
article](review/12-corrections.jpg)

## Finishing and keeping the corrections

**Done** closes the window and returns the corrected object; **Cancel**
returns the original one. The automatic classification is kept in
`phase_auto`, the corrected locations are marked in `edited`, and the
corrections are stored in `$edits`:

``` r

mov_ed$edits
table(automatic = mov_ed$data$phase_auto, corrected = mov_ed$data$phase)
```

The corrections refer to individuals and times, not to cluster numbers,
so they can be saved with the analysis and applied again, for example
after changing the arguments:

``` r

write.csv(mov_ed$edits, "corrections.csv", row.names = FALSE)

mov_new <- class.mov(link.arp(get.arp(sim_states, epsilon = eps, delta.days = 2,
                                      pct.state1 = 0.2, delta.method = "presence"),
                              thres = 24 * 3600))
mov_new <- reclass.disperseR(mov_new, edits = read.csv("corrections.csv"))
```

Finally,
[`transfer.disperseR()`](https://cherraiz.github.io/disperseR/reference/transfer.disperseR.md)
carries the corrected phases to the original GPS fixes, together with
`phase_auto` and `edited`:

``` r

fixes <- transfer.disperseR(sim_tracks, mov_ed, id.col = "ID",
                            time.col = "timestamp", max.diff = 3600)
```
