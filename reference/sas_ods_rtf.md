# Render ODS tables as RTF text

Renders PRINT, REPORT or TABULATE ODS tables to an RTF document as text
lines (standalone, without any other `sasonr` package). `x` is an ODS
table (`sas_ods_table`), a list of ODS tables or a `sas_ods` container
(`x@tables`). A plain data-frame `sas_ods_table()` with no procedure
layout renders with the default layout derived from its columns, labels
and formats. The `style` is a style name (default `"RTF"`) or a
`sas_ods_style` object; unknown styles and other table templates fail
loud with `sasonr_unsupported`.

## Usage

``` r
sas_ods_rtf(x, file = NULL, style = "RTF")
```

## Arguments

  - x:
    
    An ODS table, a list of ODS tables, or a `sas_ods` object.

  - file:
    
    `NULL` to return the RTF text lines, or a single path written with
    `writeLines()`.

  - style:
    
    An ODS style name (`"RTF"` default) or a `sas_ods_style` object.

## Value

A character vector of RTF text lines (invisibly when `file` is given).

## Examples

``` r
tbl <- sas_ods_table(data.frame(x = c(1, 2)), name = "Summary")
rtf <- sas_ods_rtf(tbl, style = "RTF")
substr(rtf[1L], 1L, 40L)
#> [1] "{\\rtf1\\ansi\\ansicpg1252\\uc1\\deff0\\deflan"
f <- tempfile(fileext = ".rtf")
invisible(sas_ods_rtf(tbl, file = f))
```
