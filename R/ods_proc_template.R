# Internal placeholder for the PROC TEMPLATE entry point of sasonr.ods (spec 26
# sections 7 and 10). Kept internal, not exported, until template compilation is
# implemented from the ODS Procedures Guide reference extract; fails loud with
# sasonr_unsupported rather than approximating template grammar or PARENT= rules.
sas_proc_template <- function(code, ...) {
  if (!is.character(code) || anyNA(code)) {
    rlang::abort(
      "`code` must be a character vector of PROC TEMPLATE lines.",
      class = "sasonr_error"
    )
  }
  abort_unsupported(
    "PROC TEMPLATE compilation (DEFINE STYLE / template store) is not implemented yet"
  )
}
