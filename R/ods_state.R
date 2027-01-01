# Pure S7 settings and destination values of the ODS layer (spec 99 groundwork).
# Neither class holds an R6 session, an environment of run state or a callback;
# helpers take values and return new values via S7::set_props().

sas_ods_check_titles <- function(x, prop) {
  if (!is.character(x) || anyNA(x) || length(x) > 10L) {
    return(paste0(
      "`",
      prop,
      "` must be a character vector of at most 10 lines without missing values"
    ))
  }
  character()
}

sas_ods_check_styled <- function(x, prop) {
  if (is.null(x)) {
    return(character())
  }
  if (!is.logical(x) || length(x) != 10L || anyNA(x)) {
    return(paste0("`", prop, "` must be NULL or 10 logical values without missing values"))
  }
  character()
}

# ODS statement settings shared between steps: TITLE and FOOTNOTE lines and
# their segment and style forms, ESCAPECHAR ("" when none is set), PROCLABEL of
# the next procedure step, ODS OUTPUT requests and ODS TRACE.
sas_ods_settings <- S7::new_class(
  "sas_ods_settings",
  package = "sasonr.ods",
  properties = list(
    titles = S7::class_character,
    footnotes = S7::class_character,
    titles_styled = S7::class_any,
    footnotes_styled = S7::class_any,
    title_segs = S7::class_any,
    footnote_segs = S7::class_any,
    escapechar = S7::class_character,
    proclabel = S7::class_any,
    ods_output = S7::class_list,
    ods_trace = S7::class_logical
  ),
  constructor = function(
    titles = sasonr.functions::settings_default_titles(),
    footnotes = character(),
    titles_styled = NULL,
    footnotes_styled = NULL,
    title_segs = NULL,
    footnote_segs = NULL,
    escapechar = "",
    proclabel = NULL,
    ods_output = list(),
    ods_trace = FALSE
  ) {
    S7::new_object(
      S7::S7_object(),
      titles = titles,
      footnotes = footnotes,
      titles_styled = titles_styled,
      footnotes_styled = footnotes_styled,
      title_segs = title_segs,
      footnote_segs = footnote_segs,
      escapechar = escapechar,
      proclabel = proclabel,
      ods_output = ods_output,
      ods_trace = ods_trace
    )
  },
  validator = function(self) {
    out <- c(
      sas_ods_check_titles(self@titles, "titles"),
      sas_ods_check_titles(self@footnotes, "footnotes"),
      sas_ods_check_styled(self@titles_styled, "titles_styled"),
      sas_ods_check_styled(self@footnotes_styled, "footnotes_styled"),
      sas_ods_check_segs(self@title_segs, "title_segs"),
      sas_ods_check_segs(self@footnote_segs, "footnote_segs")
    )
    if (
      !is.character(self@escapechar) ||
        length(self@escapechar) != 1L ||
        is.na(self@escapechar) ||
        nchar(self@escapechar) > 1L
    ) {
      out <- c(out, "`escapechar` must be one string of zero or one character")
    }
    if (
      !is.null(self@proclabel) &&
        (!is.character(self@proclabel) || length(self@proclabel) != 1L || is.na(self@proclabel))
    ) {
      out <- c(out, "`proclabel` must be NULL or one string")
    }
    if (is.data.frame(self@ods_output) || !is.list(self@ods_output)) {
      out <- c(out, "`ods_output` must be a list of requests")
    }
    if (!sas_ods_is_flag(self@ods_trace)) {
      out <- c(out, "`ods_trace` must be one logical value")
    }
    out
  }
)

ods_settings_set <- function(ods, ...) {
  if (!S7::S7_inherits(ods, sas_ods_settings)) {
    rlang::abort("`ods` must be a sas_ods_settings value.", class = "sasonr_error")
  }
  props <- list(...)
  if (!length(props)) {
    return(ods)
  }
  do.call(S7::set_props, c(list(ods), props))
}

# Open ODS destinations and open destination files passed from step to step.
# html_file and rtf_file mirror the core structures list(file, outputs) and
# list(file, outputs, bodytitle) so document writers take their fields directly.
sas_ods_dest <- S7::new_class(
  "sas_ods_dest",
  package = "sasonr.ods",
  properties = list(
    listing_open = S7::class_logical,
    html_open = S7::class_logical,
    html_file = S7::class_any,
    rtf_file = S7::class_any,
    lst_page_count = S7::class_integer
  ),
  constructor = function(
    listing_open = TRUE,
    html_open = TRUE,
    html_file = NULL,
    rtf_file = NULL,
    lst_page_count = 0L
  ) {
    lst_page_count <- if (
      is.numeric(lst_page_count) &&
        length(lst_page_count) == 1L &&
        !is.na(lst_page_count) &&
        lst_page_count == round(lst_page_count)
    ) {
      as.integer(lst_page_count)
    } else {
      lst_page_count
    }
    S7::new_object(
      S7::S7_object(),
      listing_open = listing_open,
      html_open = html_open,
      html_file = html_file,
      rtf_file = rtf_file,
      lst_page_count = lst_page_count
    )
  },
  validator = function(self) {
    out <- character()
    if (!sas_ods_is_flag(self@listing_open)) {
      out <- c(out, "`listing_open` must be one logical value")
    }
    if (!sas_ods_is_flag(self@html_open)) {
      out <- c(out, "`html_open` must be one logical value")
    }
    hf <- self@html_file
    if (
      !is.null(hf) &&
        (!is.list(hf) ||
          is.data.frame(hf) ||
          !is.character(hf$file) ||
          length(hf$file) != 1L ||
          is.na(hf$file) ||
          !is.list(hf$outputs) ||
          is.data.frame(hf$outputs))
    ) {
      out <- c(out, "`html_file` must be NULL or a list with string file and list outputs")
    }
    rf <- self@rtf_file
    if (
      !is.null(rf) &&
        (!is.list(rf) ||
          is.data.frame(rf) ||
          !is.character(rf$file) ||
          length(rf$file) != 1L ||
          is.na(rf$file) ||
          !is.list(rf$outputs) ||
          is.data.frame(rf$outputs) ||
          !is.logical(rf$bodytitle) ||
          length(rf$bodytitle) != 1L ||
          is.na(rf$bodytitle))
    ) {
      out <- c(
        out,
        "`rtf_file` must be NULL or a list with string file, list outputs and logical bodytitle"
      )
    }
    if (
      !is.integer(self@lst_page_count) ||
        length(self@lst_page_count) != 1L ||
        is.na(self@lst_page_count) ||
        self@lst_page_count < 0L
    ) {
      out <- c(out, "`lst_page_count` must be one non-negative integer")
    }
    out
  }
)

ods_dest_check_flag <- function(x, what) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    rlang::abort(paste0("`", what, "` must be one logical value."), class = "sasonr_error")
  }
  x
}

ods_dest_set_open <- function(dest, which = c("listing", "html"), open) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  which <- match.arg(which, c("listing", "html"), several.ok = TRUE)
  open <- ods_dest_check_flag(open, "open")
  props <- rep(list(open), length(which))
  names(props) <- paste0(which, "_open")
  do.call(S7::set_props, c(list(dest), props))
}

ods_dest_open_file <- function(
  dest,
  which = c("html", "rtf"),
  file,
  bodytitle = FALSE,
  line = NULL
) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  which <- match.arg(which, c("html", "rtf"))
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    rlang::abort("`file` must be one non-missing string.", class = "sasonr_error")
  }
  bodytitle <- ods_dest_check_flag(bodytitle, "bodytitle")
  if (identical(which, "html")) {
    if (!is.null(dest@html_file)) {
      abort_unsupported("ODS HTML FILE= while an HTML file is open", line)
    }
    if (!dir.exists(dirname(file))) {
      abort_unsupported(
        paste0("ODS HTML FILE= in a directory that does not exist (", dirname(file), ")"),
        line
      )
    }
    return(S7::set_props(
      dest,
      html_file = list(file = file, outputs = list()),
      html_open = TRUE
    ))
  }
  if (!is.null(dest@rtf_file)) {
    abort_unsupported("ODS RTF FILE= while the RTF destination is open", line)
  }
  S7::set_props(
    dest,
    rtf_file = list(file = file, outputs = list(), bodytitle = bodytitle)
  )
}

ods_dest_close_file <- function(dest, which = c("html", "rtf"), execute = TRUE) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  which <- match.arg(which, c("html", "rtf"))
  execute <- ods_dest_check_flag(execute, "execute")
  if (identical(which, "html")) {
    f <- dest@html_file
    if (!is.null(f) && isTRUE(execute)) {
      html_document(unlist(lapply(f$outputs, render_html_output)), NULL, f$file)
    }
    return(S7::set_props(dest, html_file = NULL, html_open = FALSE))
  }
  f <- dest@rtf_file
  if (!is.null(f) && isTRUE(execute)) {
    rtf_write_document(f$outputs, f$file, bodytitle = isTRUE(f$bodytitle))
  }
  S7::set_props(dest, rtf_file = NULL)
}

ods_dest_with_pages <- function(dest, n_new) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  if (
    !is.numeric(n_new) || length(n_new) != 1L || is.na(n_new) || n_new < 0L || n_new != round(n_new)
  ) {
    rlang::abort("`n_new` must be one non-negative whole number.", class = "sasonr_error")
  }
  S7::set_props(dest, lst_page_count = as.integer(dest@lst_page_count + n_new))
}

ods_dest_html_string <- function(dest, file = NULL) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  f <- dest@html_file
  if (is.null(f)) {
    rlang::abort("No HTML file destination is open on this value.", class = "sasonr_error")
  }
  if (!is.null(file) && (!is.character(file) || length(file) != 1L || is.na(file))) {
    rlang::abort("`file` must be NULL or one non-missing string.", class = "sasonr_error")
  }
  html_document(unlist(lapply(f$outputs, render_html_output)), NULL, file)
}

# Internal RTF entry layout of one ODS table (only ODS layout and accessors).
ods_rtf_table_of <- function(tb) {
  tpl <- ods_table_get(tb, "template")
  m <- if (identical(tpl, "base.report")) {
    layout_report(tb, "rtf")
  } else if (identical(tpl, "base.tabulate")) {
    layout_tabulate(tb, "rtf")
  } else if (identical(tpl, "base.print")) {
    layout_print(tb, "rtf")
  } else {
    NULL
  }
  list(
    template = tpl,
    by = ods_table_get(tb, "by"),
    table = ods_table_get(tb, "table"),
    render = m
  )
}

ods_dest_check_tables <- function(tables, what) {
  if (
    !is.list(tables) ||
      is.data.frame(tables) ||
      !all(vapply(tables, function(tb) S7::S7_inherits(tb, sas_ods_table), logical(1)))
  ) {
    rlang::abort(
      paste0("`", what, "` must be a list of sas_ods_table values."),
      class = "sasonr_error"
    )
  }
  invisible(TRUE)
}

ods_dest_add_step <- function(
  dest,
  tables,
  ods_settings,
  options,
  proc,
  line = NULL,
  proclabel = NULL,
  titles = NULL,
  title_segs = NULL,
  html_extra_tables = list()
) {
  if (!S7::S7_inherits(dest, sas_ods_dest)) {
    rlang::abort("`dest` must be a sas_ods_dest value.", class = "sasonr_error")
  }
  if (!S7::S7_inherits(ods_settings, sas_ods_settings)) {
    rlang::abort("`ods_settings` must be a sas_ods_settings value.", class = "sasonr_error")
  }
  ods_dest_check_tables(tables, "tables")
  ods_dest_check_tables(html_extra_tables, "html_extra_tables")
  if (!is.environment(options) && !is.list(options)) {
    rlang::abort("`options` must be an environment or list.", class = "sasonr_error")
  }
  if (!is.character(proc) || length(proc) != 1L || is.na(proc)) {
    rlang::abort("`proc` must be one string.", class = "sasonr_error")
  }
  tlines <- if (is.null(titles)) ods_settings@titles else titles
  tseg <- if (is.null(title_segs)) ods_settings@title_segs else title_segs
  if (is.null(proclabel)) {
    proclabel <- ods_settings@proclabel
  }
  fseg <- ods_settings@footnote_segs
  esc <- ods_settings@escapechar
  if (is.null(esc) || !nzchar(esc)) {
    esc <- NULL
  }
  so <- options

  html_out <- list()
  html_tables <- c(tables, html_extra_tables)
  if (length(html_tables) > 0L && isTRUE(dest@html_open)) {
    o <- list(
      proc = proc,
      line = line,
      titles = tlines,
      footnotes = ods_settings@footnotes,
      tables = html_tables,
      center = if (isTRUE(so$center_set)) isTRUE(so$center) else TRUE,
      styled = any(ods_settings@titles_styled) || any(ods_settings@footnotes_styled)
    )
    o$proclabel <- proclabel
    html_out <- list(o)
    hf <- dest@html_file
    if (!is.null(hf)) {
      tpl <- vapply(html_tables, function(tb) ods_table_get(tb, "template") %||% "", character(1))
      if (any(tpl %in% html_undrawn)) {
        abort_unsupported(paste0("the HTML output of PROC ", toupper(proc)), line)
      }
      new_hf <- list(file = hf$file, outputs = c(hf$outputs, list(o)))
      dest <- S7::set_props(dest, html_file = new_hf)
    }
  }

  if (length(tables) > 0L && !is.null(dest@rtf_file)) {
    if (isTRUE(so$landscape) || isTRUE(so$margins_set)) {
      abort_unsupported(
        "ODS RTF output under OPTIONS ORIENTATION= or the margin options",
        line
      )
    }
    if (any(vapply(c(tseg, fseg), function(x) isTRUE(x$other), logical(1)))) {
      abort_unsupported(
        "TITLE or FOOTNOTE options other than J=, BOLD and ITALIC in ODS RTF output",
        line
      )
    }
    entry <- list(
      proc = proc,
      line = line,
      titles = tlines,
      footnotes = ods_settings@footnotes,
      title_segs = tseg,
      footnote_segs = fseg,
      nocenter = isTRUE(so$center_set) && !isTRUE(so$center),
      center = isTRUE(so$center_set) && isTRUE(so$center),
      escapechar = esc,
      tables = lapply(tables, ods_rtf_table_of)
    )
    rf <- dest@rtf_file
    new_rf <- list(
      file = rf$file,
      outputs = c(rf$outputs, list(entry)),
      bodytitle = isTRUE(rf$bodytitle)
    )
    dest <- S7::set_props(dest, rtf_file = new_rf)
  }

  list(dest = dest, html_out = html_out)
}

ods_table_stamp_context <- function(tbl, ...) {
  if (!S7::S7_inherits(tbl, sas_ods_table)) {
    rlang::abort("`tbl` must be a sas_ods_table value.", class = "sasonr_error")
  }
  props <- list(...)
  if (!length(props)) {
    return(tbl)
  }
  ctx <- ods_context_set_props(tbl@context, props)
  S7::set_props(tbl, context = ctx)
}

ods_stamp_tables <- function(x, ...) {
  if (S7::S7_inherits(x, sas_ods_table)) {
    return(ods_table_stamp_context(x, ...))
  }
  if (S7::S7_inherits(x, sas_ods)) {
    return(S7::set_props(x, tables = lapply(x@tables, ods_table_stamp_context, ...)))
  }
  if (is.list(x) && !is.data.frame(x)) {
    ods_dest_check_tables(x, "x")
    return(lapply(x, ods_table_stamp_context, ...))
  }
  rlang::abort(
    "`x` must be a sas_ods_table, a sas_ods value or a list of sas_ods_table values.",
    class = "sasonr_error"
  )
}
