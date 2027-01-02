# Listing text of ODS tables

Renders PRINT, REPORT and TABULATE ODS tables to listing text lines with
the listing renderers of `sasonr.ods` (standalone, without any other
`sasonr` package). Consecutive tables of the same template share one
listing run. A plain data-frame `sas_ods_table()` with no procedure
layout renders with the default layout derived from its columns, labels
and formats.

## Usage

``` r
sas_ods_listing(x, file = NULL)
```

## Arguments

  - x:
    
    A `sas_ods_table`, a `sas_ods` container, or a list of ODS tables.

  - file:
    
    `NULL` (return the lines), or a single path written with
    `writeLines()` (returns the lines invisibly).

## Value

A `sas_listing` character vector of listing lines (invisibly when `file`
is given). `as.character()` gives the bare character vector; its
`print()` method writes the lines without quotes or row indices.

## Examples

``` r
d <- data.frame(grp = c("a", "b"), x = c(1.5, 2.5))
tbl <- sas_ods_table(d, name = "Summary")
sas_ods_listing(tbl)
#> 
#> grp     x
#> 
#>  a     1.5
#>  b     2.5
f <- tempfile(fileext = ".txt")
invisible(sas_ods_listing(tbl, file = f))
```
