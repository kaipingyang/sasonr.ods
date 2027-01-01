# Context fields of a sas_ods_table stored on its sas_ods_context (not in template
# options) by ods_table_set().
ods_table_context_fields <- c(
  "proc",
  "proc_title",
  "proclabel",
  "step",
  "titles",
  "footnotes",
  "title_runs",
  "footnote_runs",
  "title_segs",
  "footnote_segs",
  "center",
  "nocenter",
  "styled",
  "escapechar",
  "line",
  "listing"
)

# Reading an ODS table without knowing whether it is the legacy S3 tibble
# `sasonr_ods_table` or the S7 `sas_ods_table` (B2 transition).  The old
# attribute bags are the template options of the S7 table; the context fields
# are on its context object.

#' @rdname ods_table_get
#' @export
ods_table_data <- function(tbl) {
  if (S7::S7_inherits(tbl, sas_ods_table)) tbl@data else tbl
}

#' @rdname ods_table_get
#' @export
ods_table_is <- function(tbl) {
  S7::S7_inherits(tbl, sas_ods_table) || inherits(tbl, "sasonr_ods_table")
}

ods_table_by_legacy <- function(by) {
  if (is.null(by)) {
    return(NULL)
  }
  out <- list(values = by@values, text = by@text)
  if (!is.null(by@group)) {
    out$group <- by@group
  }
  if (!is.null(by@info)) {
    out$info <- by@info
  }
  out
}

#' Read an ODS table through either table class
#'
#' Works for the legacy `sasonr_ods_table` (the attributes of the tibble) and
#' for the S7 `sas_ods_table` (its properties, the template fields and the
#' template options).  `default` is returned when the field is not set.
#'
#' @param tbl An ODS table.
#' @param field The field name, as the legacy attribute name.
#' @param default The value when the field is NULL or absent.
#' @return The field value.
#' @export
#' @keywords internal
ods_table_get <- function(tbl, field, default = NULL) {
  if (!S7::S7_inherits(tbl, sas_ods_table)) {
    val <- attr(tbl, field, exact = TRUE)
    return(if (is.null(val)) default else val)
  }
  val <- switch(
    field,
    data = tbl@data,
    name = tbl@name,
    label = tbl@label,
    path = tbl@path,
    template = tbl@template@kind,
    template_name = tbl@template@name,
    cols = tbl@template@cols,
    header = tbl@template@header,
    display = tbl@template@display,
    rows = tbl@template@rows,
    notes = tbl@template@notes,
    options = tbl@template@options,
    by = ods_table_by_legacy(tbl@by),
    proc = tbl@context@proc,
    proc_title = tbl@context@proc_title,
    proclabel = tbl@context@proclabel,
    step = tbl@context@step,
    titles = tbl@context@titles,
    footnotes = tbl@context@footnotes,
    title_runs = tbl@context@title_runs,
    footnote_runs = tbl@context@footnote_runs,
    title_segs = tbl@context@title_segs,
    footnote_segs = tbl@context@footnote_segs,
    center = tbl@context@center,
    nocenter = tbl@context@nocenter,
    styled = tbl@context@styled,
    escapechar = tbl@context@escapechar,
    line = tbl@context@line,
    listing = tbl@context@listing,
    tbl@template@options[[field]]
  )
  if (is.null(val)) default else val
}

#' @rdname ods_table_get
#' @export
ods_table_set <- function(tbl, field, value) {
  if (!S7::S7_inherits(tbl, sas_ods_table)) {
    attr(tbl, field) <- value
    return(tbl)
  }
  if (field %in% ods_table_context_fields) {
    props <- list(value)
    names(props) <- field
    tbl@context <- ods_context_set_props(tbl@context, props)
    return(tbl)
  }
  switch(
    field,
    name = {
      tbl@name <- value
      tbl
    },
    label = {
      tbl@label <- value
      tbl
    },
    path = {
      tbl@path <- value
      tbl
    },
    by = {
      if (!is.null(value) && !S7::S7_inherits(value, sas_ods_by)) {
        value <- sas_ods_by(
          values = value$values %||% list(),
          text = value$text %||% "",
          group = value$group,
          info = value$info
        )
      }
      tbl@by <- value
      tbl
    },
    template = {
      tbl@template <- S7::set_props(tbl@template, kind = value)
      tbl
    },
    {
      opts <- tbl@template@options
      opts[[field]] <- value
      tbl@template <- S7::set_props(tbl@template, options = opts)
      tbl
    }
  )
}
