# Render ODS tables as an HTML document

`sas_ods_html()` renders ODS tables to one self-contained HTML document
as a character string (the style sheet of the package is embedded). It
is a public standalone renderer: `x` can be a `sas_ods_table`, an
`sas_ods` container or a list of `sas_ods_table` objects. A plain
data-frame `sas_ods_table()` built with no procedure layout renders with
the default layout derived from its columns, variable labels and
formats. On a `sas_ods` container or a stamped `sas_ods_table` its
context titles and footnotes are drawn once per shared context group.
Other packages register methods for their own result and session
classes.

## Usage

``` r
sas_ods_html(x, file = NULL)
```

## Arguments

  - x:
    
    A `sas_ods_table`, a `sas_ods` container, or a list of
    `sas_ods_table` objects (other packages also support their result
    and session classes).

  - file:
    
    `NULL`, or a path: the document is written there.

## Value

The document as one string (invisibly when `file` is given).

## Details

When `file` is `NULL` the HTML string is returned; when `file` is a
single path the document is written there and returned invisibly.

The style sheet is `system.file("css", "sasonr.css", package =
"sasonr.ods")`; the document embeds it.

## Examples

``` r
d <- data.frame(grp = c("a", "b"), x = c(1.5, 2.5))
attr(d$x, "label") <- "Value"
tbl <- sas_ods_table(d, name = "Summary", label = "Summary statistics")
doc <- sas_ods_html(tbl)
substr(doc, 1, 60)
#> [1] "<!DOCTYPE html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n<title>"
o <- sas_ods(list(tbl))
f <- tempfile(fileext = ".html")
invisible(sas_ods_html(o, file = f))
```
