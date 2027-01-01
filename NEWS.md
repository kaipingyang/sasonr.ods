# sasonr.ods 0.0.0.9010

* Add `Remotes` for `kaipingyang/sasonr.functions` and `kaipingyang/sasonr.lang`
  so standalone installation resolves the two `sasonr` dependency packages.

* Plain data-frame `sas_ods_table()` tables with default template, empty
  options and no display or row plan now render in listing, RTF and HTML with
  a default layout derived from their columns (label headings when present
  and otherwise column names, attached column formats and BEST12. for numbers
  without a format). Non-empty options without a procedure layout and unknown
  option names fail loud instead of being ignored.

* Document `sas_ods_html()` as a public standalone renderer for `sas_ods`,
  `sas_ods_table` and lists of tables, and make every package example and the
  `README.md` example run using only `sasonr.ods` and base R.

* The manifest `inst/internal_api.txt` records 63 internal export names used
  by the core package. That set of 63 internal exports is transitional and
  will shrink in the Core-3, Core-4 and Core-5 steps as the core moves off
  internal ODS entry points; no public standalone entry is removed here.

# sasonr.ods 0.0.0.9009

## Internal changes

* Add the S7 value classes `sas_ods_settings` and `sas_ods_dest` and their pure
  update and destination helpers, add `title_segs` and `footnote_segs` to
  `sas_ods_context` and context routes to `ods_table_set`, and add pure context
  stamping helpers for `sas_ods_table` and `sas_ods` values. These are internal
  exports for `sasonr`; the public API is unchanged and there are no Breaking
  changes.
