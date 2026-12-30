# sasonr.ods

`sasonr.ods` is the ODS output layer of
[sasonr](https://kaipingyang.github.io/sasonr/): ODS tables and the render
model, style definitions, and the listing, HTML and RTF renderers. It turns
the tables of a procedure into the text and documents of the selected
destination.

Inspired by the public SAS 9.4 documentation, sasonr.ods implements similar
output in R to help SAS programmers work in R more easily. Features it does
not support fail loud instead of being approximated. Compatibility with SAS
is not guaranteed. sasonr.ods is not affiliated with, endorsed by, or
sponsored by SAS Institute Inc. SAS is a registered trademark of SAS
Institute Inc.

## Installation

Install from GitHub:

```r
remotes::install_github("kaipingyang/sasonr.ods")
```

## Example

The HTML view of a `sasonr` result uses this package:

```r
res <- sasonr::sas_run("
data a;
  input grp $ x;
  datalines;
a 1
a 2
b 4
;
run;
proc means data=a;
  class grp;
  var x;
run;
")
doc <- sasonr.ods::sas_ods_html(res)
substr(doc, 1, 60)
```
