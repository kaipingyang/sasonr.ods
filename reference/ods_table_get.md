# Read an ODS table through either table class

Works for the legacy `sasonr_ods_table` (the attributes of the tibble)
and for the S7 `sas_ods_table` (its properties, the template fields and
the template options). `default` is returned when the field is not set.

## Usage

``` r
ods_table_data(tbl)

ods_table_is(tbl)

ods_table_get(tbl, field, default = NULL)

ods_table_set(tbl, field, value)
```

## Arguments

  - tbl:
    
    An ODS table.

  - field:
    
    The field name, as the legacy attribute name.

  - default:
    
    The value when the field is NULL or absent.

## Value

The field value.
