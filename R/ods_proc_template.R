# Public PROC TEMPLATE entry point of sasonr.ods (spec 26 section 7 and 10).

#' PROC TEMPLATE template compilation entry point
#'
#' Public ODS entry point named in spec 26 section 10 (`sas_proc_template()`).
#' PROC TEMPLATE compiles `DEFINE STYLE` and `TABLE` template definitions from
#' its source text and stores them in the ODS template store (no data rows are
#' processed). Compiling PROC TEMPLATE text is not implemented in this block:
#' the function fails loud with `sasonr_unsupported` instead of approximating
#' style inheritance or template semantics.
#'
#' @param code Source text of the PROC TEMPLATE step (a single character
#'   string, or lines combined with newlines).
#' @param ... Reserved for PROC TEMPLATE options; unused.
#' @return Fails loud with an error of class `sasonr_unsupported`.
#' @examples
#' # fails loud with sasonr_unsupported (no approximation of template rules)
#' cls <- tryCatch(
#'   sasonr.ods::sas_proc_template("proc template; run;"),
#'   error = function(e) class(e)[1L]
#' )
#' cls
#' @export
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
