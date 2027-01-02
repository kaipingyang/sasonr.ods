# Changelog

## sasonr.ods (development version)

  - `sas_ods` values now support `names()` for the ODS TRACE table names
    and `[[` for reading one table’s data set by table name (from
    `@output`, so repeated table names are stacked) or by positive table
    position (the table’s `@data`).

## sasonr.ods 0.0.0.9012

  - Breaking: the public style constructor `sas_style()` is renamed to
    `sas_ods_style()` with the same `name = "RTF"` default and S7 value
    properties. The old name `sas_style` is removed with no alias before
    public release.

  - `sas_ods_listing()` now returns a `sas_listing` character vector
    (plain character vector under the class, so `is.character()` and
    `as.character()` behave as before) whose `print()` method writes the
    listing lines with `cat()` without row indices or quotes and returns
    invisibly. When `file` is given the bare lines are written and the
    `sas_listing` value is returned invisibly, matching the previous
    return convention.

  - Complete the `_pkgdown.yml` reference index for all six public
    topics: `sas_ods_table`, `sas_ods`, `sas_ods_listing`,
    `sas_ods_rtf`, `sas_ods_html` and `sas_ods_style`. Exported names
    and the 63-name internal manifest are unchanged.

## sasonr.ods 0.0.0.9011

  - Move the session method of `sas_ods_html()` to the package that owns
    sessions; this package now registers no session method and its R
    sources and `NAMESPACE` contain no session class references. The
    public standalone `sas_ods_html()` signature and examples are
    unchanged.

  - `sas_ods_html()` on a `sas_ods` container or a stamped
    `sas_ods_table` now renders the context titles and footnotes of its
    tables, grouped by shared context so each context’s titles and
    footnotes are drawn once per group instead of being dropped.

  - The manifest `inst/internal_api.txt` and export counts are unchanged
    here (still 63 internal export names in the manifest and 68 exported
    names in `NAMESPACE`); the 63 internal exports remain transitional
    and shrink in later Core steps.

## sasonr.ods 0.0.0.9010

  - Add `Remotes` for `kaipingyang/sasonr.functions` and
    `kaipingyang/sasonr.lang` so standalone installation resolves the
    two `sasonr` dependency packages.

  - Plain data-frame `sas_ods_table()` tables with default template,
    empty options and no display or row plan now render in listing, RTF
    and HTML with a default layout derived from their columns (label
    headings when present and otherwise column names, attached column
    formats and BEST12. for numbers without a format). Non-empty options
    without a procedure layout and unknown option names fail loud
    instead of being ignored.

  - Document `sas_ods_html()` as a public standalone renderer for
    `sas_ods`, `sas_ods_table` and lists of tables, and make every
    package example and the `README.md` example run using only
    `sasonr.ods` and base R.

  - The manifest `inst/internal_api.txt` records 63 internal export
    names used by the core package. That set of 63 internal exports is
    transitional and will shrink in the Core-3, Core-4 and Core-5 steps
    as the core moves off internal ODS entry points; no public
    standalone entry is removed here.

## sasonr.ods 0.0.0.9009

### Internal changes

  - Add the S7 value classes `sas_ods_settings` and `sas_ods_dest` and
    their pure update and destination helpers, add `title_segs` and
    `footnote_segs` to `sas_ods_context` and context routes to
    `ods_table_set`, and add pure context stamping helpers for
    `sas_ods_table` and `sas_ods` values. These are internal exports for
    `sasonr`; the public API is unchanged and there are no Breaking
    changes.
