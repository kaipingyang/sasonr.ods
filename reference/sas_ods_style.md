# ODS style

`sas_ods_style()` gives one of the shipped ODS styles as a
`sas_ods_style` value object: its element table (one row per style
element, one column per attribute), its font table and its colour table.
An unknown style name fails loud.

## Usage

``` r
sas_ods_style(name = "RTF")
```

## Arguments

  - name:
    
    The name of a shipped ODS style: `"RTF"` or `"HTMLBlue"`.

## Value

A `sas_ods_style` S7 value object.

## Examples

``` r
st <- sas_ods_style("RTF")
st@name
#> [1] "RTF"
head(st@elements[, c("element", "font", "size")])
#>     element font size
#> 1     Table   NA   NA
#> 2    Header    1   22
#> 3 RowHeader    1   22
#> 4      Data    1   20
#> 5     Total    1   22
#> 6 BoxHeader    1   22
```
