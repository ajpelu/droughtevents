# Several sites

``` r

library(droughtevents)
library(patchwork)
```

## Why it matters

`spei_pinus` contains SPEI series for three sites along a latitudinal
gradient in Europe: Baza (south-east Spain), Pfynwald (Swiss Alps) and
Hyytiälä (southern Finland). The SPEI is standardised at each grid cell
(Vicente-Serrano et al. 2010; Beguería et al. 2014), so a value of -1.28
has the same probability at every site, relative to its own climate.
This article shows how to detect events at several sites with the same
parameters, and what can and cannot be compared between them.

## Detecting events at several sites

The series cover 1950–2024 at the three sites. Split the data by site
and apply
[`droughts()`](https://ajpelu.github.io/droughtevents/reference/droughts.md)
with the same parameters to each series:

``` r

sites <- split(spei_pinus, spei_pinus$site)
ev <- lapply(sites, droughts, vname = "spei12", threshold = -1.28)

summ <- do.call(rbind, lapply(names(ev), function(s) {
  da <- ev[[s]]$drought_assessment
  data.frame(site = s,
             n_events = nrow(da),
             drought_months = sum(da$d_duration),
             max_duration = max(da$d_duration),
             max_severity = max(da$d_severity))
}))
knitr::kable(summ, digits = 1, row.names = FALSE)
```

| site     | n_events | drought_months | max_duration | max_severity |
|:---------|---------:|---------------:|-------------:|-------------:|
| baza     |       20 |            116 |           22 |         40.9 |
| pfynwald |       15 |             77 |           11 |         20.1 |
| hyytiala |       12 |             78 |           13 |         23.7 |

## Visualising the events

``` r

labels <- c(baza = "Baza (Spain)", pfynwald = "Pfynwald (Switzerland)",
            hyytiala = "Hyytiälä (Finland)")
plots <- lapply(names(ev), function(s) {
  add_drought_events(plot_drought_ts(sites[[s]], vname = "spei12"),
                     ev[[s]], type = "polygon") +
    ggplot2::ggtitle(labels[[s]])
})
wrap_plots(plots, ncol = 1, guides = "collect") &
  ggplot2::scale_x_date(date_breaks = "10 years", date_labels = "%Y") &
  ggplot2::coord_cartesian(xlim = range(spei_pinus$date))
```

![](several-sites_files/figure-html/plot-1.png)

## What can be compared

Because the index is standardised at each site, the number of events or
of drought months does not show which site is drier. A site with more
events is not drier in absolute terms; it has more months that are dry
*for that site*.

What can be compared is how the frequency of drought changes over time
within each site. The table gives the proportion of months below three
thresholds in two periods. Under standardisation, the expected
proportion over the calibration period of the index is
`pnorm(threshold)`; it does not apply to any sub-period, but helps to
read the values.

``` r

pinus <- spei_pinus[!is.na(spei_pinus$spei12), ]
late <- pinus$date >= as.Date("1990-01-01")
thr <- c(-1, -1.28, -1.5)

prop <- do.call(rbind, lapply(thr, function(t) {
  do.call(rbind, lapply(levels(pinus$site), function(s) {
    x <- pinus$spei12[pinus$site == s]
    l <- late[pinus$site == s]
    data.frame(site = s, threshold = t, expected = pnorm(t),
               p_1950_1989 = mean(x[!l] < t),
               p_1990_2024 = mean(x[l] < t))
  }))
}))
prop$ratio <- prop$p_1990_2024 / prop$p_1950_1989
prop <- prop[order(factor(prop$site, levels = levels(pinus$site)), prop$threshold), ]
knitr::kable(prop, digits = 3, row.names = FALSE)
```

| site     | threshold | expected | p_1950_1989 | p_1990_2024 | ratio |
|:---------|----------:|---------:|------------:|------------:|------:|
| baza     |     -1.50 |    0.067 |       0.031 |       0.179 | 5.714 |
| baza     |     -1.28 |    0.100 |       0.056 |       0.231 | 4.106 |
| baza     |     -1.00 |    0.159 |       0.131 |       0.338 | 2.576 |
| pfynwald |     -1.50 |    0.067 |       0.035 |       0.081 | 2.286 |
| pfynwald |     -1.28 |    0.100 |       0.062 |       0.133 | 2.133 |
| pfynwald |     -1.00 |    0.159 |       0.104 |       0.212 | 2.034 |
| hyytiala |     -1.50 |    0.067 |       0.062 |       0.060 | 0.952 |
| hyytiala |     -1.28 |    0.100 |       0.102 |       0.088 | 0.863 |
| hyytiala |     -1.00 |    0.159 |       0.188 |       0.176 | 0.940 |

At Baza, the proportion of months below -1.28 rose from 0.06 in
1950–1989 to 0.23 in 1990–2024. The increase is larger for stricter
thresholds (ratio 2.6 to 5.7): the most intense droughts became more
frequent. At Pfynwald the proportion also increased (ratio 2 to 2.3),
while at Hyytiälä it did not change (ratio 0.9 to 1). At Pfynwald, the
proportion in 1950–1989 was below the reference value, so part of the
increase is a return towards it. At Baza, the proportion in 1990–2024 is
more than twice the reference value. The pattern is the same for the
three thresholds.

These numbers describe a contrast between two periods, not a tested
trend. Two limitations apply:

- SPEI-12 is strongly autocorrelated, so a period of several hundred
  months contains few independent values.
- The SPEI combines precipitation and potential evapotranspiration. An
  increase in drought frequency can be due to lower precipitation, to
  higher evaporative demand, or to both; the index alone cannot separate
  them.

## Practical recommendations

- **Use the same parameters at all sites.** Time scale, threshold,
  minimum duration and pooling must be the same for a comparison.
- **Do not rank sites by the number of events.** The index is
  standardised at each site.
- **Compare periods within each site.** This does not depend on the
  reference period of the index.
- **Check several thresholds.** A change that holds for -1, -1.28 and
  -1.5 is more convincing than a single value.
- **Remember the spatial scale.** A 0.5° grid cell describes the
  regional climate, not the conditions of a particular stand.

## References

Beguería, Santiago, Sergio M. Vicente-Serrano, Fergus Reig, and Borja
Latorre. 2014. “Standardized Precipitation Evapotranspiration Index
(SPEI) Revisited: Parameter Fitting, Evapotranspiration Models, Tools,
Datasets and Drought Monitoring.” *International Journal of Climatology*
34 (10): 3001–23. <https://doi.org/10.1002/joc.3887>.

Vicente-Serrano, Sergio M., Santiago Beguería, and Juan I. López-Moreno.
2010. “A Multiscalar Drought Index Sensitive to Global Warming: The
Standardized Precipitation Evapotranspiration Index.” *Journal of
Climate* 23 (7): 1696–718. <https://doi.org/10.1175/2009JCLI2909.1>.
