# ODS table

`sas_ods_table()` builds an ODS table: the raw data with its table
template, its name, label and path, and its per-step context. Without a
`template`, a default `base.print` template is derived from `data`
(columns with their names and alignment, a one-level header of the
column names, and no preformatted display or body plan). The helper
arguments (`...`) are passed to the table template constructor. Such a
default table with empty `options` renders to listing, RTF and HTML with
a default layout derived from its columns: headers use the variable
`label` attribute when present and non-empty (else the column name) and
values use the format from the column's `haven_meta` metadata
(`sas_var_meta()`) when present, or the BEST12. format for numbers;
non-empty options without a procedure layout fail loud.

## Usage

``` r
sas_ods_table(
  data,
  ...,
  template = NULL,
  name = "",
  label = "",
  path = "",
  by = NULL,
  context = sas_ods_context()
)
```

## Arguments

  - data:
    
    A data frame: the raw data component of the table.

  - ...:
    
    Arguments of the table template constructor (`kind`, `cols`,
    `header`, `display`, `rows`, `notes`, `options`, `name`), used when
    `template` is `NULL`; they must be empty when `template` is given.

  - template:
    
    `NULL`, or a `sas_table_template` object.

  - name, label, path:
    
    The ODS table name, label and path (one string each; `""` when
    unknown).

  - by:
    
    `NULL`, or a `sas_ods_by` value object (the BY variables, their line
    and the group id).

  - context:
    
    The per-step context: a `sas_ods_context` value object.

## Value

A `sas_ods_table` S7 value object.

## Details

`as.data.frame()` returns the raw data; `print()` shows the name, label,
path, data shape and context.

## Examples

``` r
tbl <- sas_ods_table(data.frame(id = c("a", "b"), x = c(1.5, 2.5)))
tbl
#> <sas_ods_table>
#>   path:     (none)
#>   data:     2 rows x 2 columns
#>   template: base.print
#>   context:  proc (none); step 0; titles 0; footnotes 0; styled FALSE
as.data.frame(tbl)
#>   id   x
#> 1  a 1.5
#> 2  b 2.5
```
