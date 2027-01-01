# Standalone listing rendering of ODS tables (spec 26 section 10: public API
# sas_ods_listing(), and R3: destination layout and listing renderers in ODS).

# Render one run of tables sharing a listing template kind.
ods_listing_run <- function(tables, kind) {
  ls <- as.integer(
    (ods_table_get(tables[[1L]], "listing") %||% list())$linesize %||% 132L
  )
  switch(
    kind,
    base.print = print_listing_tables(tables, ls),
    base.report = {
      opts <- ods_table_get(tables[[1L]], "listing") %||% list()
      ps <- opts$pagesize %||% Inf
      titles <- ods_table_get(tables[[1L]], "titles") %||% character()
      foot <- ods_table_get(tables[[1L]], "footnotes")
      nfoot <- if (is.null(foot)) NA_integer_ else length(foot)
      do.call(
        lst_c,
        lapply(
          tables,
          listing_base_report,
          ls = ls,
          ps = ps,
          ntitle = length(titles),
          nfoot = nfoot
        )
      )
    },
    base.tabulate = tab_listing_tables(tables, ls),
    abort_unsupported(
      paste0("sas_ods_listing() does not render ODS template ", kind, " yet")
    )
  )
}

# Attach the small S3 print class on the character vector of listing lines
# (both is.character() and as.character() keep plain vector semantics).
new_sas_listing <- function(lines) {
  structure(lines, class = c("sas_listing", "character"))
}

# Listing lines of a list of ODS tables: consecutive tables of one template
# kind share their listing renderer (BY lines included), runs joined by lst_c().
ods_listing_lines_of <- function(tables) {
  if (length(tables) == 0L) {
    return(character())
  }
  if (!all(vapply(tables, ods_table_is, logical(1)))) {
    abort_unsupported("sas_ods_listing() expects ODS tables")
  }
  tables <- ods_plain_prepare_tables(tables, "sas_ods_listing")
  tmpls <- vapply(tables, function(tb) ods_table_get(tb, "template"), "", USE.NAMES = FALSE)
  rl <- rle(tmpls)
  idx <- rep(seq_along(rl$lengths), rl$lengths)
  idx_vals <- seq_along(rl$lengths)
  parts <- vector("list", length(idx_vals))
  for (g in seq_along(idx_vals)) {
    i0 <- which(idx == idx_vals[g])
    run_tmpl <- tmpls[i0[1L]]
    if (!run_tmpl %in% c("base.print", "base.report", "base.tabulate")) {
      abort_unsupported(paste0("sas_ods_listing() does not render ODS template ", run_tmpl, " yet"))
    }
    parts[g] <- list(ods_listing_run(tables[i0], run_tmpl))
  }
  merged <- do.call(lst_c, parts)
  as.character(lst_console(merged))
}

#' Listing text of ODS tables
#'
#' Renders PRINT, REPORT and TABULATE ODS tables to listing text lines with
#' the listing renderers of `sasonr.ods` (standalone, without any other
#' `sasonr` package). Consecutive tables of the same template share one
#' listing run. A plain data-frame `sas_ods_table()` with no procedure layout
#' renders with the default layout derived from its columns, labels and
#' formats.
#'
#' @param x A `sas_ods_table`, a `sas_ods` container, or a list of ODS tables.
#' @param file `NULL` (return the lines), or a single path written with
#'   `writeLines()` (returns the lines invisibly).
#' @return A `sas_listing` character vector of listing lines (invisibly when
#'   `file` is given). `as.character()` gives the bare character vector; its
#'   `print()` method writes the lines without quotes or row indices.
#' @examples
#' d <- data.frame(grp = c("a", "b"), x = c(1.5, 2.5))
#' tbl <- sas_ods_table(d, name = "Summary")
#' sas_ods_listing(tbl)
#' f <- tempfile(fileext = ".txt")
#' invisible(sas_ods_listing(tbl, file = f))
#' @export
sas_ods_listing <- function(x, file = NULL) UseMethod("sas_ods_listing")

#' @export
sas_ods_listing.default <- function(x, file = NULL) {
  rlang::abort(
    "`x` must be a sas_ods_table, a sas_ods object or a list of ODS tables.",
    class = "sasonr_error"
  )
}

#' @export
sas_ods_listing.sas_ods <- function(x, file = NULL) {
  lines <- new_sas_listing(ods_listing_lines_of(x@tables))
  if (is.null(file)) {
    return(lines)
  }
  writeLines(as.character(lines), file)
  invisible(lines)
}

#' @export
sas_ods_listing.sas_ods_table <- function(x, file = NULL) {
  sas_ods_listing(list(x), file = file)
}

#' @export
sas_ods_listing.list <- function(x, file = NULL) {
  lines <- new_sas_listing(ods_listing_lines_of(x))
  if (is.null(file)) {
    return(lines)
  }
  writeLines(as.character(lines), file)
  invisible(lines)
}

# Print listing lines directly with one line per element and no quotes or
# indices; an empty listing prints nothing.  Returns x invisibly.
#' @export
print.sas_listing <- function(x, ...) {
  if (length(x)) {
    cat(x, sep = "\n")
  }
  invisible(x)
}

S7::method(sas_ods_listing, sas_ods) <- sas_ods_listing.sas_ods
S7::method(sas_ods_listing, sas_ods_table) <- sas_ods_listing.sas_ods_table
