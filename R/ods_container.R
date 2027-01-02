# The S7 `sas_ods` value: one step result's, a session's or a program result's
# ODS output (spec 26 section 10, decision R2, and its B3 review).
# Only `@tables` is stored; the other properties are read-only computed
# properties, so nothing is stored twice:
#   @tables  list of sas_ods_table
#   @output  the ODS OUTPUT data sets by table name
#   @listing  listing text lines of the tables (PRINT, REPORT and TABULATE)
#   @names   table names (ODS TRACE information)
#   @paths   table paths (ODS TRACE information)
# A caller whose tables need an ODS OUTPUT writer (the core for a procedure
# result) subclasses `sas_ods` and overrides only the `@output` getter.

sas_ods_output_default <- function(tables) {
  if (!length(tables)) {
    return(list())
  }
  tnames <- vapply(tables, function(t) t@name, character(1), USE.NAMES = FALSE)
  uniq <- unique(tnames)
  out <- lapply(uniq, function(nm) {
    hit <- tables[tnames == nm]
    if (length(hit) == 1L) {
      hit[[1L]]@data
    } else {
      vctrs::vec_rbind(!!!lapply(hit, function(t) t@data))
    }
  })
  names(out) <- uniq
  out
}

#' ODS output of a step result, a session or a program result
#'
#' `sas_ods` holds the ODS tables of a step, a session or a program result in
#' `@tables`. Its computed read-only properties give the rest without storing
#' copies: `@output` (the data components by table name, stacked when a table
#' name occurs more than once), `@listing` (listing text lines rendered by ODS
#' for PRINT, REPORT and TABULATE tables), `@names` and `@paths` (ODS TRACE names
#' and paths).
#'
#' @param tables A `sas_ods_table` or a list of `sas_ods_table` objects.
#' @return A `sas_ods` S7 value object.
#' @details
#' `names(x)` returns the ODS TRACE table names (the same character vector as
#' `x@names`). `x[[i]]` returns one table's data set as a data frame, not a
#' `sas_ods_table` object: with one string `i` it returns `x@output[[i]]` (so
#' repeated table names are stacked and a subclass's `@output` getter is used),
#' and with one positive whole number `i` it returns the `@data` of the table
#' at position `i` in `x@tables`. An unknown table name fails with an error
#' listing the available table names; other subscript types also fail.
#' @examples
#' a <- sas_ods_table(data.frame(x = c(1, 2)), name = "Summary")
#' o <- sas_ods(list(a))
#' o@names
#' o@output$Summary
#' names(o)
#' o[["Summary"]]
#' o[[1]]
#' @export
sas_ods <- S7::new_class(
  "sas_ods",
  package = "sasonr.ods",
  properties = list(
    tables = S7::class_list,
    output = S7::new_property(
      S7::class_list,
      getter = function(self) sas_ods_output_default(self@tables)
    ),
    listing = S7::new_property(
      S7::class_character,
      getter = function(self) ods_listing_lines_of(self@tables)
    ),
    names = S7::new_property(
      S7::class_character,
      getter = function(self) vapply(self@tables, function(t) t@name, "", USE.NAMES = FALSE)
    ),
    paths = S7::new_property(
      S7::class_character,
      getter = function(self) vapply(self@tables, function(t) t@path, "", USE.NAMES = FALSE)
    )
  ),
  constructor = function(tables = list()) {
    if (S7::S7_inherits(tables, sas_ods_table)) {
      tables <- list(tables)
    }
    S7::new_object(S7::S7_object(), tables = tables)
  },
  validator = function(self) {
    if (is.data.frame(self@tables) || !is.list(self@tables)) {
      return("`tables` must be a list of sas_ods_table objects")
    }
    if (!all(vapply(self@tables, function(t) S7::S7_inherits(t, sas_ods_table), logical(1)))) {
      return("`tables` must be a list of sas_ods_table objects")
    }
    NULL
  }
)

# Base-generic methods for reaching table data sets by name or position.
# Character `i` reads `@output` (so a subclass `@output` getter and stacked
# repeated names are respected); positive whole `i` reads that table's
# `@data`. Both return the data frame itself, not a `sas_ods_table`.

S7::method(names, sas_ods) <- function(x) {
  x@names
}

S7::method(`[[`, sas_ods) <- function(x, i, ...) {
  if (is.character(i) && length(i) == 1L && !is.na(i)) {
    out <- x@output
    if (!(i %in% names(out))) {
      known <- names(out)
      rlang::abort(
        paste0(
          "Unknown ODS table name ",
          encodeString(i, quote = '"'),
          ": available table names are ",
          if (length(known)) paste(known, collapse = ", ") else "(none)"
        ),
        class = "sasonr_error"
      )
    }
    return(out[[i]])
  }
  if (
    is.numeric(i) &&
      length(i) == 1L &&
      !is.na(i) &&
      is.finite(i) &&
      i >= 1 &&
      i == round(i)
  ) {
    return(x@tables[[i]]@data)
  }
  rlang::abort(
    "`i` must be one table name (a string) or one positive table position",
    class = "sasonr_error"
  )
}

# `S7::method<-` on a base generic leaves an S7 external generic under the
# generic's name in the package namespace (see `ods_classes.R`). Remove those
# local bindings so `names()` and `[[` on ordinary R objects are not shadowed
# under `pkgload::load_all()`; `.onLoad` calls `S7::methods_register()`.
if (exists("names", inherits = FALSE)) {
  rm(names)
}
if (exists("[[", inherits = FALSE)) {
  rm("[[")
}
