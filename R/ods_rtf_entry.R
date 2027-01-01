# Public RTF rendering entry point for ODS tables (spec 26 section 9 and section 10).

# Build one RTF body row block for one ODS table.
ods_rtf_table_rows <- function(tb, style_obj, index0) {
  tpl <- ods_table_get(tb, "template")
  m <- switch(
    tpl,
    base.print = layout_print(tb, "rtf"),
    base.report = layout_report(tb, "rtf"),
    base.tabulate = layout_tabulate(tb, "rtf"),
    abort_unsupported(paste0("sas_ods_rtf() for ODS template ", tpl))
  )
  rows <- switch(
    tpl,
    base.print = rtf_print_table(m, style_obj),
    base.report = rtf_report_table(m, style_obj),
    base.tabulate = rtf_tabulate_table(m, NULL, style_obj)
  )
  rows[1L] <- paste0(rtf_glue, rows[1L])
  if (index0 > 0L) c(rtf_bookmark(index0), rows) else rows
}

#' Render ODS tables as RTF text
#'
#' Renders PRINT, REPORT or TABULATE ODS tables to an RTF document as text
#' lines (standalone, without any other `sasonr` package). `x` is an ODS table
#' (`sas_ods_table`), a list of ODS tables or a `sas_ods` container (`x@tables`).
#' A plain data-frame `sas_ods_table()` with no procedure layout renders with
#' the default layout derived from its columns, labels and formats. The
#' `style` is a style name (default `"RTF"`) or a `sas_ods_style` object; unknown
#' styles and other table templates fail loud with `sasonr_unsupported`.
#'
#' @param x An ODS table, a list of ODS tables, or a `sas_ods` object.
#' @param file `NULL` to return the RTF text lines, or a single path written
#'   with `writeLines()`.
#' @param style An ODS style name (`"RTF"` default) or a `sas_ods_style` object.
#' @return A character vector of RTF text lines (invisibly when `file` is
#'   given).
#' @examples
#' tbl <- sas_ods_table(data.frame(x = c(1, 2)), name = "Summary")
#' rtf <- sas_ods_rtf(tbl, style = "RTF")
#' substr(rtf[1L], 1L, 40L)
#' f <- tempfile(fileext = ".rtf")
#' invisible(sas_ods_rtf(tbl, file = f))
#' @export
sas_ods_rtf <- function(x, file = NULL, style = "RTF") {
  style_obj <- if (is.character(style)) ods_style(style) else style
  tables <- if (S7::S7_inherits(x, sas_ods)) {
    x@tables
  } else if (ods_table_is(x)) {
    list(x)
  } else if (is.list(x) && (length(x) == 0L || all(vapply(x, ods_table_is, logical(1))))) {
    x
  } else {
    rlang::abort(
      "`x` must be an ODS table, a list of ODS tables or a sas_ods object.",
      class = "sasonr_error"
    )
  }
  tables <- ods_plain_prepare_tables(tables, "sas_ods_rtf")
  frame <- rtf_frame(NULL, style_obj)
  if (length(tables) == 0L) {
    doc <- rtf_prefix(style_obj, frame = frame, empty = TRUE)
  } else {
    body <- vector("list", length(tables))
    for (k in seq_along(tables)) {
      body[k] <- list(ods_rtf_table_rows(tables[[k]], style_obj, k - 1L))
    }
    doc <- c(rtf_prefix(style_obj, frame = frame), unlist(body, use.names = FALSE), "\\pard}")
  }
  lines <- strsplit(rtf_doc_lines(doc), "\n", fixed = TRUE)[[1L]]
  if (is.null(file)) {
    return(lines)
  }
  writeLines(lines, file, useBytes = TRUE)
  invisible(lines)
}
