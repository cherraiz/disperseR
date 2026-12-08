# Correct the classification by hand

Applies manual corrections to a classified `disperseR` object and
reclassifies the movements, so that each correction also updates the
phases that depend on it. The corrections are kept in `$edits` and can
be applied again to another classification of the same data, for example
after changing the parameters.

## Usage

``` r
reclass.disperseR(
  data,
  edits = NULL,
  action = NULL,
  ID = NULL,
  from = NULL,
  to = NULL,
  value = NA,
  comment = NA
)
```

## Arguments

- data:

  An object of class `disperseR` returned by
  [`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
  (or by a previous call to `reclass.disperseR()`).

- edits:

  Optional data.frame of corrections with columns `action`, `ID`,
  `from`, `to` and, optionally, `value` and `comment`. For example, the
  `$edits` element of another corrected object.

- action, ID, from, to, value, comment:

  A single correction, as an alternative to `edits`. See Details.

## Value

The `disperseR` object with the new classification in `phase`, the
automatic one in `phase_auto`, `edited` (`TRUE` for locations changed by
hand), `arp_manual` (`TRUE`/`FALSE` for locations set as ARP or not ARP
by hand), and the corrections in `$edits`.

## Details

Each correction applies to the locations of one individual between
`from` and `to` (both included). Four actions are available:

- `"not_arp"`:

  The locations are not an ARP; they become part of a movement. Linking
  never turns them back into an ARP.

- `"arp"`:

  The locations are an ARP. With `value = "new"` (default) they form a
  new area. With `value` set to a time, they join the area where the
  individual was at that time. An area set with `"new"` is not linked
  automatically to other areas; use `"merge"` to join it to one. Setting
  part of an existing ARP as `"new"` splits it.

- `"merge"`:

  The area where the individual was at time `from` and the area where it
  was at time `to` are the same area.

- `"phase"`:

  The locations get the phase given in `value` (`"ARP"`, `"Type 0"`,
  `"Type 1"`, `"Type 2"`, `"Type 3"` or `"Type 2 or Type 1"`). This only
  changes the label and does not update other phases; use it for cases
  the rules cannot produce.

After the corrections of areas (`"not_arp"`, `"arp"` and `"merge"`),
[`link.arp()`](https://cherraiz.github.io/disperseR/reference/link.arp.md)
and
[`class.mov()`](https://cherraiz.github.io/disperseR/reference/class.mov.md)
are run again with the arguments stored in `$params`, so the movements
before and after a corrected area are reclassified. Then all `"phase"`
corrections are applied.

Times can be POSIXct values or character strings such as
`"2024-03-26 06:00"`, read in the time zone of the data. The cluster
summaries (`cluster_summary`, `arp_clusters`) still describe the
automatic clusters of
[`get.arp()`](https://cherraiz.github.io/disperseR/reference/get.arp.md).

## Examples

``` r
eps <- get.epsilon(sim_states)
#> Computing a global threshold using all data combined.
arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
mov <- class.mov(link.arp(arp, thres = 24 * 3600))

# A daytime rest of M01 is not part of its second area
mov2 <- reclass.disperseR(mov, action = "not_arp", ID = "M01",
                          from = "2024-03-26 06:00", to = "2024-03-26 18:30",
                          comment = "Rest before arrival")
mov2$edits
#>    action  ID                from                  to value             comment
#> 1 not_arp M01 2024-03-26 06:00:00 2024-03-26 18:30:00  <NA> Rest before arrival
table(mov2$data$phase_auto[mov2$data$edited], mov2$data$phase[mov2$data$edited])
#>      
#>       Type 2
#>   ARP     13

# The two areas of M01 are the same area: its movements become loops
mov3 <- reclass.disperseR(mov, action = "merge", ID = "M01",
                          from = "2024-03-10 12:00", to = "2024-03-30 12:00")
phase.summary(mov3)[phase.summary(mov3)$ID == "M01", c("phase", "start", "end")]
#>     phase               start                 end
#> 18 Type 0 2024-03-01 12:00:52 2024-03-04 02:00:52
#> 19    ARP 2024-03-04 03:00:52 2024-03-21 22:00:52
#> 20 Type 1 2024-03-21 23:00:52 2024-03-26 05:00:52
#> 21    ARP 2024-03-26 06:00:52 2024-04-02 18:00:52
#> 22 Type 1 2024-04-02 19:00:52 2024-04-05 18:00:52
#> 23    ARP 2024-04-05 19:00:52 2024-04-10 20:00:52
#> 24 Type 1 2024-04-10 21:00:52 2024-04-14 19:00:52
#> 25    ARP 2024-04-14 20:00:52 2024-04-19 22:00:52

# Apply the same corrections to another classification
mov4 <- class.mov(link.arp(get.arp(sim_states, epsilon = eps, delta.days = 2,
                                   pct.state1 = 0.2, delta.method = "presence"),
                           thres = 24 * 3600))
mov4 <- reclass.disperseR(mov4, edits = mov3$edits)
```
