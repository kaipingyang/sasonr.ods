# The S7 value classes of the data-first ODS layer (spec 26 section 9-10,
# design note 2026-12-31, blocks B1-B2).  The legacy S3 `sasonr_ods_table`
# and its constructor were removed at the end of B2; the renderers read these
# objects.
#
# - `sas_ods_table`: the raw data (`data`) with its `template`, `name`,
#   `label`, `path`, `by` (NULL or `sas_ods_by`) and per-step `context`.
#   `as.data.frame()` returns `data`; `print()` shows identity and context.
# - `sas_table_template`: `name` (PROC TEMPLATE name or NULL), `kind`, `cols`
#   (name, label, format, align, role, hidden, width, var, stat, info),
#   `header` (level, text, span, columns, role), `display` (the preformatted
#   character data of the table, the same rows and columns as the data),
#   `rows` (the declarative body plan: which display rows are printed and
#   how they break, see below), `notes` and `options` (kind-specific content
#   options from `sas_ods_option_specs`).
# - `sas_ods_context`: the per-step context (`proc`, `proc_title`,
#   `proclabel`, `step`, the title and footnote lines and their runs, the
#   list geometry and `line`).
# - `sas_ods_style`: `name`, `parent`, the `fonts` and `colors` tables and the
#   `elements` table (one row per style element, one column per attribute).
#
# `sas_ods_cols()`, `sas_ods_header()`, `sas_ods_by()`, `sas_ods_context()`,
# `sas_table_template()`, `sas_style_new()` and `sas_style_names()` stay
# internal in B1. `sas_ods_style()` and `sas_ods_table()` are the public
# constructors.
#
# Validators run at construction (and on `@<-`, as S7 does) and their
# messages name the property. The `rows` body plan is a data frame with a
# required integer `row` column (references into `display`) and the optional
# columns `part` (render part, default "body"), `header`, `keep_next`,
# `page_before`, `group`, `listing_only`; missing columns are filled with
# their defaults when the template is built.

sas_ods_template_kinds <- c(
  "base.print",
  "base.tabulate",
  "base.report",
  "base.summary",
  "base.means",
  "base.sql",
  "base.log",
  "base.datastep.table",
  "base.freq",
  "base.freq.oneway",
  "base.freq.crosstab",
  "base.freq.list",
  "base.freq.chisq",
  "base.freq.fisher",
  "base.freq.cmh",
  "base.freq.commonrr",
  "base.freq.breslow",
  "base.freq.relrisk",
  "base.freq.relriskcl",
  "base.freq.riskdiff",
  "base.freq.riskdiffcl",
  "base.freq.binomial",
  "base.freq.onewaychisq",
  "base.freq.nlevels",
  "base.freq.lines",
  "base.univariate",
  "base.univariate.Location",
  "base.univariate.Measures",
  "base.univariate.Moments",
  "base.univariate.Quantiles",
  "base.univariate.ExtObs",
  "base.univariate.lines",
  "compare.datasets",
  "compare.empty"
)

sas_ods_col_names <- c(
  "name",
  "label",
  "format",
  "align",
  "role",
  "hidden",
  "width",
  "var",
  "stat",
  "info"
)
sas_ods_header_names <- c("level", "text", "span", "columns", "role")
sas_ods_col_roles <- c("class", "stat", "var", "label")
sas_ods_header_roles <- c("class", "stat", "var", "label", "title")
sas_ods_aligns <- c("left", "center", "right", "decimal")

sas_ods_row_plan_names <- c(
  "row",
  "part",
  "header",
  "keep_next",
  "page_before",
  "group",
  "listing_only"
)
sas_ods_row_parts <- c("head", "rowhead", "body", "summary", "box", "line", "text")

sas_ods_listing_fields <- c("pagesize", "linesize", "date", "number", "formdlim", "page")

# The style elements of the shipped RTF style (inst/rtf/styles/rtf.csv); a
# style may not define an element outside them (R7: unknown elements fail
# loud). Rendering still checks that the element a cell names exists in the
# style and that an attribute has a value (ods_style_attrs()).
sas_ods_style_elements <- c(
  "Table",
  "Header",
  "RowHeader",
  "Data",
  "Total",
  "BoxHeader",
  "DataEmphasis",
  "LineContent",
  "BeforeCaption",
  "Byline",
  "SystemTitle",
  "SystemFooter"
)

# The kind-specific content options of a template. The names are the content
# settings the procedures carry today (the old per-table attribute bags);
# an option outside this list fails loud. `NULL` is accepted as "not set";
# the values of the simple options are type checked.
sas_ods_option_specs <- list(
  split = "string",
  noobs = "flag",
  uniform = "flag",
  n = "flag",
  label = "flag",
  headline = "flag",
  headskip = "flag",
  noheader = "flag",
  byline = "flag",
  exact = "flag",
  has_cl = "flag",
  box = "list",
  misstext = "string",
  scores = "string",
  level = "string",
  nkey = "count",
  freq_group = "count",
  column = "count",
  nmiss = "count",
  table = "count",
  page_number = "count",
  lines = "character",
  freq = "list",
  row_header = "list",
  formats = "list",
  cell_stats = "list",
  format_source = "list",
  heading = "character",
  decor = "flag",
  sql = "list",
  levels = "list",
  cells = "list",
  report = "list",
  print = "list",
  page = "any"
)

# Small value predicates ----------------------------------------------------

sas_ods_is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

sas_ods_is_nonempty_string <- function(x) {
  sas_ods_is_string(x) && nzchar(x)
}

sas_ods_is_flag <- function(x) {
  is.logical(x) && length(x) == 1L && !is.na(x)
}

sas_ods_is_count <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x == round(x) && x >= 0
}

sas_ods_is_positive_number <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && x > 0
}

sas_ods_is_whole_number <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x == round(x) && x >= 0
}

sas_ods_invalid <- function(what, msgs) {
  rlang::abort(
    paste0(what, " object is invalid:\n", paste0("- ", msgs, collapse = "\n")),
    class = "S7_error_validation_failed"
  )
}

# Whole numeric values are stored as integers; a non-whole or missing value
# is left for the validator to report.
sas_ods_as_integer <- function(x) {
  if (is.numeric(x) && all(is.na(x) | (is.finite(x) & x == round(x)))) {
    as.integer(x)
  } else {
    x
  }
}

# Validators -----------------------------------------------------------------

sas_ods_check_cols <- function(cols) {
  need <- sas_ods_col_names
  if (!is.data.frame(cols) || !all(need %in% names(cols))) {
    return(paste0("`cols` must be a data frame with the columns ", paste(need, collapse = ", ")))
  }
  out <- character()
  if (
    !is.character(cols$name) ||
      anyNA(cols$name) ||
      any(!nzchar(cols$name)) ||
      anyDuplicated(cols$name)
  ) {
    out <- c(out, "`cols$name` must be unique non-empty strings")
  }
  if (!is.character(cols$label)) {
    out <- c(out, "`cols$label` must be character")
  }
  if (!is.list(cols$format)) {
    out <- c(out, "`cols$format` must be a list")
  }
  if (!is.character(cols$align) || anyNA(cols$align) || !all(cols$align %in% sas_ods_aligns)) {
    out <- c(
      out,
      paste0("`cols$align` must be one of ", paste(sas_ods_aligns, collapse = ", "))
    )
  }
  if (!is.character(cols$role) || anyNA(cols$role) || !all(cols$role %in% sas_ods_col_roles)) {
    out <- c(
      out,
      paste0("`cols$role` must be one of ", paste(sas_ods_col_roles, collapse = ", "))
    )
  }
  if (!is.logical(cols$hidden) || anyNA(cols$hidden)) {
    out <- c(out, "`cols$hidden` must be logical without missing values")
  }
  if (!is.numeric(cols$width)) {
    out <- c(out, "`cols$width` must be NA or positive numbers")
  } else if (any(!is.na(cols$width) & !(is.finite(cols$width) & cols$width > 0))) {
    out <- c(out, "`cols$width` must be NA or positive numbers")
  }
  if (!is.character(cols$var)) {
    out <- c(out, "`cols$var` must be character")
  }
  if (!is.character(cols$stat)) {
    out <- c(out, "`cols$stat` must be character")
  }
  if (!is.list(cols$info)) {
    out <- c(out, "`cols$info` must be a list")
  }
  out
}

sas_ods_check_header <- function(header, cols_names) {
  need <- sas_ods_header_names
  if (!is.data.frame(header) || !all(need %in% names(header))) {
    return(paste0(
      "`header` must be a data frame with the columns ",
      paste(need, collapse = ", ")
    ))
  }
  out <- character()
  if (!is.integer(header$level) || anyNA(header$level) || any(header$level < 1L)) {
    out <- c(out, "`header$level` must be positive integers")
  }
  if (!is.list(header$text)) {
    out <- c(out, "`header$text` must be a list of character vectors")
  } else {
    ok <- vapply(
      header$text,
      function(x) is.character(x) && !anyNA(x) && length(x) >= 1L,
      logical(1)
    )
    if (!all(ok)) {
      out <- c(out, "`header$text` must be a list of character vectors")
    }
  }
  if (!is.integer(header$span) || anyNA(header$span) || any(header$span < 1L)) {
    out <- c(out, "`header$span` must be positive integers")
  }
  if (!is.list(header$columns)) {
    out <- c(out, "`header$columns` must be a list of column names")
  } else {
    ok <- vapply(
      header$columns,
      function(x) is.character(x) && !anyNA(x),
      logical(1)
    )
    if (!all(ok)) {
      out <- c(out, "`header$columns` must be a list of column names")
    } else if (!all(unlist(header$columns, use.names = FALSE) %in% cols_names)) {
      out <- c(out, "`header$columns` must refer to columns of `cols`")
    }
  }
  if (
    !is.character(header$role) ||
      anyNA(header$role) ||
      !all(header$role %in% sas_ods_header_roles)
  ) {
    out <- c(
      out,
      paste0(
        "`header$role` must be one of ",
        paste(sas_ods_header_roles, collapse = ", ")
      )
    )
  }
  out
}

sas_ods_check_display <- function(display, cols_names) {
  if (is.null(display)) {
    return(character())
  }
  if (!is.data.frame(display)) {
    return("`display` must be NULL or a data frame")
  }
  out <- character()
  if (!all(vapply(display, is.character, logical(1)))) {
    out <- c(out, "`display` must hold character columns")
  }
  if (!identical(names(display), cols_names)) {
    out <- c(out, "`display` must have the column names of `cols`")
  }
  if (any(vapply(display, function(v) anyNA(v), logical(1)))) {
    out <- c(out, "`display` must not contain missing values")
  }
  out
}

sas_ods_check_rows <- function(rows) {
  if (is.null(rows)) {
    return(character())
  }
  if (!is.data.frame(rows)) {
    return("`rows` must be NULL or a data frame")
  }
  if (!"row" %in% names(rows)) {
    return("`rows` must have the column row")
  }
  out <- character()
  extra <- setdiff(names(rows), sas_ods_row_plan_names)
  if (length(extra)) {
    out <- c(
      out,
      paste0("`rows` has unknown columns: ", paste(extra, collapse = ", "))
    )
  }
  if (!is.integer(rows$row) || anyNA(rows$row) || any(rows$row < 1L)) {
    out <- c(out, "`rows$row` must be positive integers")
  }
  if ("part" %in% names(rows)) {
    if (
      !is.character(rows$part) ||
        anyNA(rows$part) ||
        !all(rows$part %in% sas_ods_row_parts)
    ) {
      out <- c(
        out,
        paste0("`rows$part` must be one of ", paste(sas_ods_row_parts, collapse = ", "))
      )
    }
  }
  for (nm in c("header", "keep_next", "page_before", "listing_only")) {
    if (nm %in% names(rows)) {
      v <- rows[[nm]]
      if (!is.logical(v) || anyNA(v)) {
        out <- c(out, paste0("`rows$", nm, "` must be logical without missing values"))
      }
    }
  }
  if ("group" %in% names(rows)) {
    v <- rows$group
    ok <- is.character(v) || (is.numeric(v) && all(is.na(v) | (is.finite(v) & v == round(v))))
    if (!ok) {
      out <- c(out, "`rows$group` must be integers or characters")
    }
  }
  out
}

sas_ods_check_rows_display <- function(rows, display) {
  if (is.null(rows)) {
    return(character())
  }
  if (is.null(display)) {
    return("`rows` must be NULL when `display` is NULL")
  }
  if (!is.data.frame(rows) || !"row" %in% names(rows)) {
    return(character())
  }
  if (
    is.integer(rows$row) &&
      !anyNA(rows$row) &&
      any(rows$row < 1L | rows$row > nrow(display))
  ) {
    return("`rows$row` must refer to rows of `display`")
  }
  character()
}

sas_ods_check_runs <- function(runs, prop) {
  if (is.null(runs)) {
    return(character())
  }
  need <- c("line", "seg", "just", "kind", "text")
  if (!is.data.frame(runs) || !all(need %in% names(runs))) {
    return(paste0(
      "`",
      prop,
      "` must be NULL or a data frame with the columns ",
      paste(need, collapse = ", ")
    ))
  }
  out <- character()
  if (!is.integer(runs$line) || anyNA(runs$line) || any(runs$line < 1L | runs$line > 10L)) {
    out <- c(out, paste0("`", prop, "$line` must be integers from 1 to 10"))
  }
  if (!is.integer(runs$seg) || anyNA(runs$seg) || any(runs$seg < 1L)) {
    out <- c(out, paste0("`", prop, "$seg` must be positive integers"))
  }
  if (!is.character(runs$just) || anyNA(runs$just) || !all(runs$just %in% c("l", "c", "r"))) {
    out <- c(out, paste0("`", prop, "$just` must be one of l, c, r"))
  }
  if (!is.character(runs$kind) || anyNA(runs$kind) || !all(runs$kind %in% c("text", "field"))) {
    out <- c(out, paste0("`", prop, "$kind` must be text or field"))
  }
  if (!is.character(runs$text) || anyNA(runs$text)) {
    out <- c(out, paste0("`", prop, "$text` must be character without missing values"))
  } else if (is.character(runs$kind)) {
    f <- !is.na(runs$kind) & runs$kind == "field"
    if (!all(runs$text[f] %in% c("page", "numpages"))) {
      out <- c(out, paste0("`", prop, "` fields must be page or numpages"))
    }
  }
  n <- nrow(runs)
  if (n > 1L && is.integer(runs$line) && is.integer(runs$seg)) {
    dl <- diff(runs$line)
    ds <- diff(runs$seg)
    if (any(dl < 0L) || any(dl == 0L & ds < 0L)) {
      out <- c(out, paste0("`", prop, "` must be ordered by line and segment"))
    }
  }
  out
}

sas_ods_check_listing <- function(listing) {
  if (is.null(listing)) {
    return(character())
  }
  if (!is.list(listing)) {
    return("`listing` must be NULL or a list of listing options")
  }
  nms <- names(listing)
  if (
    length(listing) &&
      (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms))
  ) {
    return("`listing` must be a named list with unique names")
  }
  out <- character()
  unknown <- setdiff(nms, sas_ods_listing_fields)
  if (length(unknown)) {
    out <- c(
      out,
      paste0("`listing` has unknown fields: ", paste(unknown, collapse = ", "))
    )
  }
  check <- function(nm, ok, msg) {
    if (nm %in% nms && !is.null(listing[[nm]]) && !ok(listing[[nm]])) {
      out <<- c(out, msg)
    }
  }
  check(
    "pagesize",
    sas_ods_is_positive_number,
    "`listing$pagesize` must be one positive number"
  )
  check(
    "linesize",
    function(x) sas_ods_is_positive_number(x) && is.finite(x),
    "`listing$linesize` must be one positive finite number"
  )
  check("date", sas_ods_is_flag, "`listing$date` must be one logical value")
  check("number", sas_ods_is_flag, "`listing$number` must be one logical value")
  check(
    "formdlim",
    sas_ods_is_string,
    "`listing$formdlim` must be one string"
  )
  check(
    "page",
    function(x) sas_ods_is_whole_number(x) || sas_ods_is_string(x),
    "`listing$page` must be one non-negative whole number or string"
  )
  out
}

sas_ods_check_options <- function(options) {
  if (!is.list(options)) {
    return("`options` must be a list")
  }
  nms <- names(options)
  if (
    length(options) &&
      (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms))
  ) {
    return("`options` must be a named list with unique names")
  }
  out <- character()
  unknown <- setdiff(nms, names(sas_ods_option_specs))
  if (length(unknown)) {
    out <- c(
      out,
      paste0("`options` has unknown options: ", paste(unknown, collapse = ", "))
    )
  }
  for (nm in intersect(nms, names(sas_ods_option_specs))) {
    v <- options[[nm]]
    if (is.null(v)) {
      next
    }
    spec <- sas_ods_option_specs[[nm]]
    ok <- switch(
      spec,
      string = sas_ods_is_string(v),
      flag = sas_ods_is_flag(v),
      count = sas_ods_is_count(v),
      character = is.character(v) && !anyNA(v),
      list = is.list(v),
      any = TRUE,
      FALSE
    )
    if (!ok) {
      out <- c(out, paste0("`options$", nm, "` has the wrong type (", spec, ")"))
    }
  }
  out
}

sas_ods_check_fonts <- function(fonts) {
  need <- c("slot", "family", "pitch", "charset", "name")
  if (!is.data.frame(fonts) || !all(need %in% names(fonts))) {
    return(paste0(
      "`fonts` must be NULL or a data frame with the columns ",
      paste(need, collapse = ", ")
    ))
  }
  out <- character()
  for (nm in c("slot", "pitch", "charset")) {
    v <- fonts[[nm]]
    if (!is.numeric(v) || anyNA(v) || any(v != round(v))) {
      out <- c(out, paste0("`fonts$", nm, "` must be whole numbers without missing values"))
    }
  }
  for (nm in c("family", "name")) {
    v <- fonts[[nm]]
    if (!is.character(v) || anyNA(v)) {
      out <- c(out, paste0("`fonts$", nm, "` must be character without missing values"))
    }
  }
  out
}

sas_ods_check_colors <- function(colors) {
  need <- c("index", "red", "green", "blue")
  if (!is.data.frame(colors) || !all(need %in% names(colors))) {
    return(paste0(
      "`colors` must be NULL or a data frame with the columns ",
      paste(need, collapse = ", ")
    ))
  }
  out <- character()
  for (nm in need) {
    v <- colors[[nm]]
    if (!is.numeric(v) || anyNA(v)) {
      out <- c(out, paste0("`colors$", nm, "` must be numbers without missing values"))
    } else if (nm != "index" && any(v < 0 | v > 255)) {
      out <- c(out, paste0("`colors$", nm, "` must be between 0 and 255"))
    } else if (nm == "index" && any(v != round(v))) {
      out <- c(out, "`colors$index` must be whole numbers")
    }
  }
  if (is.numeric(colors$index) && anyDuplicated(colors$index)) {
    out <- c(out, "`colors$index` must be unique")
  }
  out
}

sas_ods_check_style <- function(self) {
  out <- character()
  if (!sas_ods_is_nonempty_string(self@name)) {
    out <- c(out, "`name` must be one non-empty string")
  }
  if (!is.null(self@parent) && !sas_ods_is_nonempty_string(self@parent)) {
    out <- c(out, "`parent` must be NULL or one non-empty string")
  }
  el <- self@elements
  if (!is.data.frame(el) || !"element" %in% names(el)) {
    out <- c(out, "`elements` must be a data frame with an element column")
  } else if (
    !is.character(el$element) ||
      anyNA(el$element) ||
      any(!nzchar(el$element)) ||
      anyDuplicated(el$element)
  ) {
    out <- c(out, "`elements$element` must be unique non-empty strings")
  } else if (!all(el$element %in% sas_ods_style_elements)) {
    out <- c(
      out,
      paste0(
        "`elements$element` has unknown elements: ",
        paste(setdiff(el$element, sas_ods_style_elements), collapse = ", ")
      )
    )
  }
  if (!is.null(self@fonts)) {
    out <- c(out, sas_ods_check_fonts(self@fonts))
  }
  if (!is.null(self@colors)) {
    out <- c(out, sas_ods_check_colors(self@colors))
  }
  out
}

# Constructors ---------------------------------------------------------------

sas_ods_cols <- function(
  name = character(),
  label = NA_character_,
  format = list(NULL),
  align = "left",
  role = "stat",
  hidden = FALSE,
  width = NA_real_,
  var = NA_character_,
  stat = NA_character_,
  info = list(NULL)
) {
  n <- length(name)
  ods_new_tibble(list(
    name = name,
    label = vctrs::vec_recycle(label, n),
    format = vctrs::vec_recycle(format, n),
    align = vctrs::vec_recycle(align, n),
    role = vctrs::vec_recycle(role, n),
    hidden = vctrs::vec_recycle(hidden, n),
    width = vctrs::vec_recycle(width, n),
    var = vctrs::vec_recycle(var, n),
    stat = vctrs::vec_recycle(stat, n),
    info = vctrs::vec_recycle(info, n)
  ))
}

sas_ods_header <- function(
  level = integer(),
  text = list(),
  span = integer(),
  columns = list(),
  role = character()
) {
  ods_header(level = level, text = text, span = span, columns = columns, role = role)
}

sas_ods_default_cols <- function(data) {
  n <- ncol(data)
  nm <- names(data)
  align <- unname(vapply(
    data,
    function(v) if (is.numeric(v) || is.integer(v)) "right" else "left",
    ""
  ))
  sas_ods_cols(
    name = nm,
    label = rep(NA_character_, n),
    format = rep(list(NULL), n),
    align = align,
    role = rep("var", n),
    hidden = rep(FALSE, n),
    width = rep(NA_real_, n),
    var = rep(NA_character_, n),
    stat = rep(NA_character_, n),
    info = rep(list(NULL), n)
  )
}

sas_ods_header_from_cols <- function(cols) {
  n <- nrow(cols)
  text <- cols$name
  lab <- !is.na(cols$label) & nzchar(cols$label)
  text[lab] <- cols$label[lab]
  sas_ods_header(
    level = rep(1L, n),
    text = as.list(text),
    span = rep(1L, n),
    columns = as.list(cols$name),
    role = cols$role
  )
}

sas_ods_normalize_header <- function(header) {
  if (!is.data.frame(header)) {
    return(header)
  }
  if ("level" %in% names(header) && is.numeric(header$level)) {
    header$level <- sas_ods_as_integer(header$level)
  }
  if ("span" %in% names(header) && is.numeric(header$span)) {
    header$span <- sas_ods_as_integer(header$span)
  }
  header
}

sas_ods_normalize_rows <- function(rows) {
  if (!is.data.frame(rows) || !"row" %in% names(rows)) {
    return(rows)
  }
  if (!all(names(rows) %in% sas_ods_row_plan_names)) {
    return(rows)
  }
  if (is.numeric(rows$row)) {
    rows$row <- sas_ods_as_integer(rows$row)
  }
  defaults <- list(
    part = "body",
    header = FALSE,
    keep_next = FALSE,
    page_before = FALSE,
    group = NA_integer_,
    listing_only = FALSE
  )
  for (nm in names(defaults)) {
    if (!nm %in% names(rows)) {
      rows[[nm]] <- rep(defaults[[nm]], nrow(rows))
    }
  }
  rows[, sas_ods_row_plan_names, drop = FALSE]
}

sas_ods_normalize_runs <- function(runs) {
  if (!is.data.frame(runs)) {
    return(runs)
  }
  if ("line" %in% names(runs) && is.numeric(runs$line)) {
    runs$line <- sas_ods_as_integer(runs$line)
  }
  if ("seg" %in% names(runs) && is.numeric(runs$seg)) {
    runs$seg <- sas_ods_as_integer(runs$seg)
  }
  runs
}

sas_ods_by <- new_class(
  "sas_ods_by",
  properties = list(
    values = class_list,
    text = class_character,
    group = class_any,
    info = class_any
  ),
  constructor = function(values = list(), text = "", group = NULL, info = NULL) {
    if (is.numeric(group)) {
      group <- sas_ods_as_integer(group)
    }
    new_object(
      S7_object(),
      values = values,
      text = text,
      group = group,
      info = info
    )
  },
  validator = function(self) {
    out <- character()
    if (!is.list(self@values)) {
      out <- c(out, "`values` must be a list")
    } else if (length(self@values)) {
      nms <- names(self@values)
      if (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
        out <- c(out, "`values` must be a named list of unique names")
      }
    }
    if (!sas_ods_is_string(self@text)) {
      out <- c(out, "`text` must be one string")
    }
    if (!is.null(self@group)) {
      ok <- is.atomic(self@group) && length(self@group) == 1L && !is.na(self@group)
      if (!ok) {
        out <- c(out, "`group` must be NULL or one non-missing value")
      }
    }
    if (!is.null(self@info) && !is.list(self@info)) {
      out <- c(out, "`info` must be NULL or a list")
    }
    out
  }
)

sas_ods_context <- new_class(
  "sas_ods_context",
  properties = list(
    proc = class_character,
    proc_title = class_any,
    proclabel = class_any,
    step = class_any,
    titles = class_character,
    footnotes = class_character,
    title_runs = class_any,
    footnote_runs = class_any,
    center = class_any,
    nocenter = class_any,
    styled = class_logical,
    escapechar = class_any,
    line = class_any,
    listing = class_any,
    title_segs = class_any,
    footnote_segs = class_any
  ),
  constructor = function(
    proc = "",
    proc_title = NULL,
    proclabel = NULL,
    step = 0L,
    titles = character(),
    footnotes = character(),
    title_runs = NULL,
    footnote_runs = NULL,
    center = NULL,
    nocenter = NULL,
    styled = FALSE,
    escapechar = NULL,
    line = NULL,
    listing = NULL,
    title_segs = list(),
    footnote_segs = list()
  ) {
    step <- sas_ods_as_integer(step)
    line <- sas_ods_as_integer(line)
    new_object(
      S7_object(),
      proc = proc,
      proc_title = proc_title,
      proclabel = proclabel,
      step = step,
      titles = titles,
      footnotes = footnotes,
      title_runs = sas_ods_normalize_runs(title_runs),
      footnote_runs = sas_ods_normalize_runs(footnote_runs),
      center = center,
      nocenter = nocenter,
      styled = styled,
      escapechar = escapechar,
      line = line,
      listing = listing,
      title_segs = title_segs,
      footnote_segs = footnote_segs
    )
  },
  validator = function(self) {
    out <- character()
    if (!sas_ods_is_string(self@proc)) {
      out <- c(out, "`proc` must be one string")
    }
    if (!is.null(self@proc_title) && !sas_ods_is_string(self@proc_title)) {
      out <- c(out, "`proc_title` must be NULL or one string")
    }
    if (!is.null(self@proclabel) && !sas_ods_is_string(self@proclabel)) {
      out <- c(out, "`proclabel` must be NULL or one string")
    }
    if (
      !is.integer(self@step) ||
        length(self@step) != 1L ||
        is.na(self@step) ||
        self@step < 0L
    ) {
      out <- c(out, "`step` must be one non-negative integer")
    }
    if (!is.character(self@titles) || anyNA(self@titles)) {
      out <- c(out, "`titles` must be character without missing values")
    }
    if (!is.character(self@footnotes) || anyNA(self@footnotes)) {
      out <- c(out, "`footnotes` must be character without missing values")
    }
    out <- c(out, sas_ods_check_runs(self@title_runs, "title_runs"))
    out <- c(out, sas_ods_check_runs(self@footnote_runs, "footnote_runs"))
    for (nm in c("center", "nocenter")) {
      v <- prop(self, nm)
      if (!is.null(v) && !sas_ods_is_flag(v)) {
        out <- c(out, paste0("`", nm, "` must be NULL or one logical value"))
      }
    }
    if (isTRUE(self@center) && isTRUE(self@nocenter)) {
      out <- c(out, "`center` and `nocenter` cannot both be TRUE")
    }
    if (!sas_ods_is_flag(self@styled)) {
      out <- c(out, "`styled` must be one logical value")
    }
    if (!is.null(self@escapechar)) {
      ok <- sas_ods_is_string(self@escapechar) && nchar(self@escapechar) == 1L
      if (!ok) {
        out <- c(out, "`escapechar` must be NULL or one character")
      }
    }
    if (!is.null(self@line)) {
      ok <- is.integer(self@line) &&
        length(self@line) == 1L &&
        !is.na(self@line) &&
        self@line >= 0L
      if (!ok) {
        out <- c(out, "`line` must be NULL or one non-negative integer")
      }
    }
    out <- c(out, sas_ods_check_listing(self@listing))
    out <- c(out, sas_ods_check_segs(self@title_segs, "title_segs"))
    out <- c(out, sas_ods_check_segs(self@footnote_segs, "footnote_segs"))
    out
  }
)

# TITLEn / FOOTNOTEn segment lists of lines 1-10: each non-NULL entry is a list
# with character just (l, c, r or NA for default justification), text of the
# same length, and one logical other flag (extra keys such as styled allowed).
sas_ods_check_segs <- function(segs, prop) {
  if (is.null(segs)) {
    return(character())
  }
  if (!is.list(segs) || is.data.frame(segs) || length(segs) > 10L) {
    return(paste0("`", prop, "` must be NULL or a list of at most 10 lines"))
  }
  bad <- vapply(
    segs,
    function(sg) {
      if (is.null(sg)) {
        return(FALSE)
      }
      if (!is.list(sg) || is.data.frame(sg)) {
        return(TRUE)
      }
      if (!all(c("just", "text", "other") %in% names(sg))) {
        return(TRUE)
      }
      if (!is.character(sg$just) || !is.character(sg$text) || anyNA(sg$text)) {
        return(TRUE)
      }
      if (length(sg$just) != length(sg$text)) {
        return(TRUE)
      }
      if (!is.logical(sg$other) || length(sg$other) != 1L || is.na(sg$other)) {
        return(TRUE)
      }
      any(!is.na(sg$just) & !(sg$just %in% c("l", "c", "r")))
    },
    logical(1)
  )
  if (any(bad)) {
    return(paste0(
      "`",
      prop,
      "` lines must have character just (l, c, r or NA) and text of equal length and one logical other"
    ))
  }
  character()
}

# Update named properties of a sas_ods_context with the same coercions as the
# constructor (integer step/line, normalised runs, "" escapechar as NULL), with
# S7 property checks and validator run via set_props().
ods_context_set_props <- function(ctx, props) {
  if (!length(props)) {
    return(ctx)
  }
  nms <- names(props)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    rlang::abort("context properties must be named", class = "sasonr_error")
  }
  for (nm in c("step", "line")) {
    hit <- which(nms == nm)
    if (length(hit) == 1L && !is.null(props[[hit]])) {
      props[hit] <- list(sas_ods_as_integer(props[[hit]]))
    }
  }
  for (nm in c("title_runs", "footnote_runs")) {
    hit <- which(nms == nm)
    if (length(hit) == 1L && !is.null(props[[hit]])) {
      props[hit] <- list(sas_ods_normalize_runs(props[[hit]]))
    }
  }
  hit <- which(nms == "escapechar")
  if (length(hit) == 1L && identical(props[[hit]], "")) {
    props[hit] <- list(NULL)
  }
  do.call(S7::set_props, c(list(ctx), props))
}

sas_table_template <- new_class(
  "sas_table_template",
  properties = list(
    name = class_any,
    kind = class_character,
    cols = class_data.frame,
    header = class_data.frame,
    display = class_any,
    rows = class_any,
    notes = class_character,
    options = class_list
  ),
  constructor = function(
    data = NULL,
    kind = "base.print",
    cols = NULL,
    header = NULL,
    display = NULL,
    rows = NULL,
    notes = character(),
    options = list(),
    name = NULL
  ) {
    if (!is.null(data) && !is.data.frame(data)) {
      sas_ods_invalid("sas_table_template", "`data` must be NULL or a data frame")
    }
    if (is.null(cols)) {
      cols <- if (is.null(data)) sas_ods_cols() else sas_ods_default_cols(data)
    }
    if (
      is.null(header) &&
        is.data.frame(cols) &&
        all(c("name", "label", "role") %in% names(cols)) &&
        is.character(cols$name) &&
        is.character(cols$label) &&
        is.character(cols$role)
    ) {
      header <- sas_ods_header_from_cols(cols)
    }
    if (is.null(header)) {
      header <- sas_ods_header()
    }
    out <- new_object(
      S7_object(),
      name = name,
      kind = kind,
      cols = cols,
      header = sas_ods_normalize_header(header),
      display = display,
      rows = sas_ods_normalize_rows(rows),
      notes = notes,
      options = options
    )
    if (!is.null(data)) {
      errs <- character()
      if (!identical(out@cols$name, names(data))) {
        errs <- c(errs, "`cols$name` must name the columns of `data` in order")
      }
      if (!is.null(out@display) && !identical(dim(out@display), dim(data))) {
        errs <- c(errs, "`display` must have the rows and columns of `data`")
      }
      if (length(errs)) {
        sas_ods_invalid("sas_table_template", errs)
      }
    }
    out
  },
  validator = function(self) {
    out <- character()
    if (!is.null(self@name) && !sas_ods_is_nonempty_string(self@name)) {
      out <- c(out, "`name` must be NULL or one non-empty string")
    }
    if (
      !sas_ods_is_string(self@kind) ||
        !self@kind %in% sas_ods_template_kinds
    ) {
      out <- c(
        out,
        paste0("`kind` must be one of ", paste(sas_ods_template_kinds, collapse = ", "))
      )
    }
    out <- c(out, sas_ods_check_cols(self@cols))
    cols_names <- if (
      is.data.frame(self@cols) &&
        "name" %in% names(self@cols) &&
        is.character(self@cols$name)
    ) {
      self@cols$name
    } else {
      character()
    }
    out <- c(out, sas_ods_check_header(self@header, cols_names))
    out <- c(out, sas_ods_check_display(self@display, cols_names))
    out <- c(out, sas_ods_check_rows(self@rows))
    out <- c(out, sas_ods_check_rows_display(self@rows, self@display))
    if (!is.character(self@notes) || anyNA(self@notes)) {
      out <- c(out, "`notes` must be character without missing values")
    }
    out <- c(out, sas_ods_check_options(self@options))
    out
  }
)

# The style class. The public constructor takes a shipped style name; the
# internal sas_style_new() hands the class constructor a spec object through
# the same `name` argument so the public signature stays sas_ods_style(name).
sas_style_cache <- new.env(parent = emptyenv())

sas_style_names <- function() {
  c("RTF", "HTMLBlue")
}

#' ODS style
#'
#' `sas_ods_style()` gives one of the shipped ODS styles as a `sas_ods_style` value
#' object: its element table (one row per style element, one column per
#' attribute), its font table and its colour table. An unknown style name
#' fails loud.
#'
#' @param name The name of a shipped ODS style: `"RTF"` or `"HTMLBlue"`.
#' @return A `sas_ods_style` S7 value object.
#' @examples
#' st <- sas_ods_style("RTF")
#' st@name
#' head(st@elements[, c("element", "font", "size")])
#' @export
sas_ods_style <- new_class(
  "sas_ods_style",
  properties = list(
    name = class_character,
    parent = class_any,
    fonts = class_any,
    colors = class_any,
    elements = class_data.frame
  ),
  constructor = function(name = "RTF") {
    if (inherits(name, "sasonr_ods_style_spec")) {
      spec <- unclass(name)
      return(new_object(
        S7_object(),
        name = spec$name,
        parent = spec$parent,
        fonts = spec$fonts,
        colors = spec$colors,
        elements = spec$elements
      ))
    }
    if (!sas_ods_is_string(name) || !nzchar(name)) {
      rlang::abort("`name` must be one ODS style name", class = "sasonr_error")
    }
    if (!name %in% sas_style_names()) {
      abort_unsupported(paste0("the ODS style ", name))
    }
    cached <- sas_style_cache[[name]]
    if (!is.null(cached)) {
      return(cached)
    }
    st <- ods_style(name)
    out <- new_object(
      S7_object(),
      name = st$name,
      parent = NULL,
      fonts = st$fonts,
      colors = st$colors,
      elements = st$elements
    )
    sas_style_cache[[name]] <- out
    out
  },
  validator = function(self) sas_ods_check_style(self)
)

sas_style_new <- function(name, elements, fonts = NULL, colors = NULL, parent = NULL) {
  sas_ods_style(structure(
    list(
      name = name,
      parent = parent,
      fonts = fonts,
      colors = colors,
      elements = elements
    ),
    class = "sasonr_ods_style_spec"
  ))
}

#' ODS table
#'
#' `sas_ods_table()` builds an ODS table: the raw data with its table
#' template, its name, label and path, and its per-step context. Without a
#' `template`, a default `base.print` template is derived from `data`
#' (columns with their names and alignment, a one-level header of the column
#' names, and no preformatted display or body plan). The helper arguments
#' (`...`) are passed to the table template constructor. Such a default table
#' with empty `options` renders to listing, RTF and HTML with a default
#' layout derived from its columns: headers use the variable `label`
#' attribute when present and non-empty (else the column name) and values use
#' the format from the column's `haven_meta` metadata (`sas_var_meta()`) when
#' present, or the BEST12. format for numbers; non-empty options without a
#' procedure layout fail loud.
#'
#' `as.data.frame()` returns the raw data; `print()` shows the name, label,
#' path, data shape and context.
#'
#' @param data A data frame: the raw data component of the table.
#' @param ... Arguments of the table template constructor
#'   (`kind`, `cols`, `header`, `display`, `rows`, `notes`, `options`,
#'   `name`), used when `template` is `NULL`; they must be empty when
#'   `template` is given.
#' @param template `NULL`, or a `sas_table_template` object.
#' @param name,label,path The ODS table name, label and path (one string
#'   each; `""` when unknown).
#' @param by `NULL`, or a `sas_ods_by` value object (the BY variables, their
#'   line and the group id).
#' @param context The per-step context: a `sas_ods_context` value object.
#' @return A `sas_ods_table` S7 value object.
#' @examples
#' tbl <- sas_ods_table(data.frame(id = c("a", "b"), x = c(1.5, 2.5)))
#' tbl
#' as.data.frame(tbl)
#' @export
sas_ods_table <- new_class(
  "sas_ods_table",
  properties = list(
    data = class_data.frame,
    template = sas_table_template,
    name = class_character,
    label = class_character,
    path = class_character,
    by = class_any,
    context = sas_ods_context
  ),
  constructor = function(
    data,
    ...,
    template = NULL,
    name = "",
    label = "",
    path = "",
    by = NULL,
    context = sas_ods_context()
  ) {
    dots <- list(...)
    if (is.null(template)) {
      template <- do.call(
        sas_table_template,
        c(list(data = data), dots)
      )
    } else if (length(dots)) {
      sas_ods_invalid(
        "sas_ods_table",
        "`...` must be empty when `template` is given"
      )
    }
    new_object(
      S7_object(),
      data = data,
      template = template,
      name = name,
      label = label,
      path = path,
      by = by,
      context = context
    )
  },
  validator = function(self) {
    out <- character()
    for (nm in c("name", "label", "path")) {
      v <- prop(self, nm)
      if (!sas_ods_is_string(v)) {
        out <- c(out, paste0("`", nm, "` must be one string"))
      }
    }
    if (!is.null(self@by) && !S7_inherits(self@by, sas_ods_by)) {
      out <- c(out, "`by` must be NULL or a sas_ods_by")
    }
    cols_names <- if (
      is.data.frame(self@template@cols) &&
        "name" %in% names(self@template@cols) &&
        is.character(self@template@cols$name)
    ) {
      self@template@cols$name
    } else {
      character()
    }
    if (!identical(cols_names, names(self@data))) {
      out <- c(out, "`template@cols$name` must name the columns of `data` in order")
    }
    if (
      !is.null(self@template@display) &&
        !identical(dim(self@template@display), dim(self@data))
    ) {
      out <- c(out, "`template@display` must have the rows and columns of `data`")
    }
    out
  }
)

# Methods --------------------------------------------------------------------

S7::method(print, sas_ods_table) <- function(x, ...) {
  ctx <- x@context
  cat("<sas_ods_table>")
  if (nzchar(x@name)) {
    cat(" ", x@name, sep = "")
  }
  if (nzchar(x@label)) {
    cat(" (", x@label, ")", sep = "")
  }
  cat("\n")
  cat("  path:     ", if (nzchar(x@path)) x@path else "(none)", "\n", sep = "")
  cat(
    "  data:     ",
    nrow(x@data),
    " rows x ",
    ncol(x@data),
    " columns\n",
    sep = ""
  )
  cat(
    "  template: ",
    x@template@kind,
    if (!is.null(x@template@name)) paste0(" (", x@template@name, ")") else "",
    "\n",
    sep = ""
  )
  bits <- c(
    paste0("proc ", if (nzchar(ctx@proc)) ctx@proc else "(none)"),
    if (!is.null(ctx@proc_title)) paste0("title ", ctx@proc_title),
    if (!is.null(ctx@proclabel)) paste0("proclabel ", ctx@proclabel),
    paste0("step ", ctx@step),
    paste0("titles ", length(ctx@titles)),
    paste0("footnotes ", length(ctx@footnotes)),
    if (!is.null(ctx@center)) paste0("center ", ctx@center),
    if (!is.null(ctx@nocenter)) paste0("nocenter ", ctx@nocenter),
    paste0("styled ", ctx@styled),
    if (!is.null(ctx@escapechar)) paste0("escapechar ", ctx@escapechar),
    if (!is.null(ctx@line)) paste0("line ", ctx@line),
    if (!is.null(ctx@listing)) paste0("listing ", length(ctx@listing), " fields")
  )
  cat("  context:  ", paste(bits, collapse = "; "), "\n", sep = "")
  if (length(ctx@titles)) {
    for (t in ctx@titles) {
      cat("  title:    ", t, "\n", sep = "")
    }
  }
  if (length(ctx@footnotes)) {
    for (t in ctx@footnotes) {
      cat("  footnote: ", t, "\n", sep = "")
    }
  }
  if (!is.null(x@by)) {
    cat("  by:       ", x@by@text, "\n", sep = "")
  }
  invisible(x)
}

S7::method(as.data.frame, sas_ods_table) <- function(x, row.names = NULL, optional = FALSE, ...) {
  x@data
}

# `S7::method<-` on a base S3 generic leaves an S7 external generic under the
# generic's name in the package namespace. `pkgload::load_all()` attaches
# those internal bindings, which would shadow `base::print()` and
# `base::as.data.frame()` for every object (including the legacy S3
# `sasonr_ods_table`). Remove the local bindings: the S3 methods are already
# registered for the class, and `.onLoad` calls `S7::methods_register()`.
rm(print, as.data.frame)
