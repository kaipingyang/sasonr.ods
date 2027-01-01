# sasonr.ods

`sasonr.ods` is the ODS output layer of
[sasonr](https://kaipingyang.github.io/sasonr/): ODS tables and the render
model, style definitions, and the listing, HTML and RTF renderers. It turns
tables into the text and documents of the selected destination and runs
standalone without loading or calling a core `sasonr` package.

Inspired by the public SAS 9.4 documentation, sasonr.ods implements similar
output in R to help SAS programmers work in R more easily. Features it does
not support fail loud instead of being approximated. Compatibility with SAS
is not guaranteed. sasonr.ods is not affiliated with, endorsed by, or
sponsored by SAS Institute Inc. SAS is a registered trademark of SAS
Institute Inc.

## Installation

Install from GitHub:

```
remotes::install_github("kaipingyang/sasonr.ods")
```

## Example

Build an ODS table from a data frame and render it to listing, RTF and HTML
with only `sasonr.ods` and base R:

```r
library(sasonr.ods)

d <- data.frame(grp = c("a", "b"), x = c(1.5, 2.5))
attr(d$x, "label") <- "Value"
tbl <- sas_ods_table(d, name = "Summary", label = "Summary statistics")

print(sas_ods_listing(tbl))
rtf <- sas_ods_rtf(tbl)
substr(rtf[1L], 1L, 40L)

doc <- sas_ods_html(tbl)
substr(doc, 1, 60)
```
