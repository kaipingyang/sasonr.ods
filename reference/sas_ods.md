# ODS output of a step result, a session or a program result

`sas_ods` holds the ODS tables of a step, a session or a program result
in `@tables`. Its computed read-only properties give the rest without
storing copies: `@output` (the data components by table name, stacked
when a table name occurs more than once), `@listing` (listing text lines
rendered by ODS for PRINT, REPORT and TABULATE tables), `@names` and
`@paths` (ODS TRACE names and paths).

## Usage

``` r
sas_ods(tables = list())
```

## Arguments

  - tables:
    
    A `sas_ods_table` or a list of `sas_ods_table` objects.

## Value

A `sas_ods` S7 value object.

## Details

`names(x)` returns the ODS TRACE table names (the same character vector
as `x@names`). `x[[i]]` returns one table's data set as a data frame,
not a `sas_ods_table` object: with one string `i` it returns
`x@output[[i]]` (so repeated table names are stacked and a subclass's
`@output` getter is used), and with one positive whole number `i` it
returns the `@data` of the table at position `i` in `x@tables`. An
unknown table name fails with an error listing the available table
names; other subscript types also fail.

## Examples

``` r
a <- sas_ods_table(data.frame(x = c(1, 2)), name = "Summary")
o <- sas_ods(list(a))
o@names
#> [1] "Summary"
o@output$Summary
#>   x
#> 1 1
#> 2 2
names(o)
#> [1] "Summary"
o[["Summary"]]
#>   x
#> 1 1
#> 2 2
o[[1]]
#>   x
#> 1 1
#> 2 2
```
