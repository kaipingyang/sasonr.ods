# sasonr.ods 0.0.0.9009

## Internal changes

* Add the S7 value classes `sas_ods_settings` and `sas_ods_dest` and their pure
  update and destination helpers, add `title_segs` and `footnote_segs` to
  `sas_ods_context` and context routes to `ods_table_set`, and add pure context
  stamping helpers for `sas_ods_table` and `sas_ods` values. These are internal
  exports for `sasonr`; the public API is unchanged and there are no Breaking
  changes.
