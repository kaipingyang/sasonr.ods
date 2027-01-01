# Default layout for plain data-frame ODS tables (no procedure layout bag).
#
# [doc] Default layout follows the PROC PRINT reference extract (section 1
# default variable order, section 2 NOOBS and LABEL, and procedure_output
# default columns lines 28 to 41; doc chapter PRINT Procedure, docset proc
# of the Base SAS 9.4 Procedures Guide, Seventh Edition): variables in
# input order, variable labels as headings when present and non-empty and
# column names otherwise, attached column formats applied and BEST12. for
# numbers without a format, and no observation-number column on this value
# path.  [doc] Section 2 states label headings under LABEL and suppressing
# the observation number under NOOBS; section 1 states input column order.

# A plain data-frame table is the default base.print template of
# sas_ods_table() with no options, no display plan and no row plan.  Procedure
# tables carry their layout bag in options[["print"]] so they never match.
ods_plain_table_p <- function(tb) {
  S7::S7_inherits(tb, sas_ods_table) &&
    identical(tb@template@kind, "base.print") &&
    length(tb@template@options) == 0L &&
    is.null(tb@template@display) &&
    is.null(tb@template@rows)
}

# Build the print layout bag of a plain table from its data columns.
ods_plain_print_bag <- function(tb) {
  df <- tb@data
  nms <- names(df)
  nc <- length(nms)
  if (nc < 1L) {
    abort_unsupported("a default table layout for a data frame with no columns")
  }
  desc <- sas_descriptor(df)
  # SAS day numbers count from 1960-01-01 while R Date values count from 1970
  day_shift <- -as.numeric(as.Date("1960-01-01"))
  specs <- lapply(seq_len(nc), function(j) {
    col <- df[[j]]
    is_char <- is.character(col)
    fmt <- desc@formats[[j]]
    lab <- desc@labels[[j]]
    has_lab <- !is.null(lab) && is.character(lab) && length(lab) == 1L && !is.na(lab) && nzchar(lab)
    lfmt <- FALSE
    fw <- NULL
    minw <- NULL
    if (!is_char && !is.null(fmt)) {
      if (!is.null(fmt$name) && nzchar(fmt$name) && !is.null(user_fmt(fmt$name, FALSE))) {
        lfmt <- TRUE
      } else {
        w <- fmt_width(fmt, FALSE)
        if (!is.null(w) && !is.na(w)) fw <- as.integer(w)
      }
      if (lfmt && !is.null(fmt$w) && !is.na(fmt$w)) fw <- as.integer(fmt$w)
    } else if (is_char && !is.null(fmt) && !is.null(fmt$w) && !is.na(fmt$w)) {
      minw <- as.integer(fmt$w)
    }
    x_in <- if (is_char) {
      as.character(col)
    } else if (inherits(col, "Date")) {
      as.numeric(col) + day_shift
    } else {
      as.numeric(col)
    }
    vals <- proc_value_text(x_in, list(fmt = fmt))
    vals[is.na(vals)] <- ""
    list(
      col = list(
        name = nms[[j]],
        head = if (has_lab) lab else nms[[j]],
        label = has_lab,
        char = is_char,
        obs = FALSE,
        fw = fw,
        minw = minw,
        label_fmt = lfmt,
        label_fmt_w = isTRUE(lfmt && !is.null(fw))
      ),
      text = list(values = vals)
    )
  })
  data_label <- if (nzchar(tb@label)) {
    tb@label
  } else if (nzchar(tb@name)) {
    tb@name
  } else {
    "Data Set"
  }
  list(
    cols = lapply(specs, `[[`, "col"),
    text = lapply(specs, `[[`, "text"),
    sums = character(),
    data_label = data_label,
    last = TRUE,
    n = NULL,
    split = NULL,
    first = TRUE,
    row_header = FALSE,
    id_n = 0L
  )
}

# Return a table carrying the derived print layout bag so the existing
# listing and RTF renderers draw it without changes.
ods_plain_layout_table <- function(tb) {
  bag <- ods_plain_print_bag(tb)
  sas_ods_table(
    data = tb@data,
    name = tb@name,
    label = tb@label,
    path = tb@path,
    by = tb@by,
    context = tb@context,
    options = list(print = bag)
  )
}

# Map plain tables to their derived layout bag and fail loud on base.print
# tables that carry no print layout bag and are not plain default tables.
ods_plain_prepare_tables <- function(tables, what) {
  lapply(tables, function(tb) {
    if (ods_plain_table_p(tb)) {
      return(ods_plain_layout_table(tb))
    }
    if (
      identical(ods_table_get(tb, "template"), "base.print") &&
        is.null(ods_table_get(tb, "print"))
    ) {
      abort_unsupported(paste0(
        what,
        " for a base.print table with unsupported or incomplete options"
      ))
    }
    tb
  })
}

# Standalone HTML table lines for a plain data-frame table (no provider needed).
ods_plain_html_table <- function(tb) {
  bag <- ods_plain_print_bag(tb)
  nc <- length(bag$cols)
  nr <- nrow(tb@data)
  heads <- vapply(bag$cols, function(c) c$head, "")
  vals <- lapply(bag$text, `[[`, "values")
  data_mat <- matrix(unlist(vals, use.names = FALSE), nrow = nr, ncol = nc, byrow = FALSE)
  mat <- rbind(heads, data_mat)
  just <- vapply(bag$cols, function(c) if (isTRUE(c$char)) "l" else "r", "")
  text <- as.vector(t(mat))
  cells <- html_grid_cells(
    r0 = rep(seq.int(1L, nr + 1L), each = nc),
    c0 = rep(seq.int(1L, nc), times = nr + 1L),
    text = text,
    kind = c(rep("header", nc), rep("data", nc * nr)),
    align = rep(just, times = nr + 1L),
    attrs = rep("", length(text))
  )
  summary <- if (nzchar(tb@label)) {
    tb@label
  } else if (nzchar(tb@name)) {
    tb@name
  } else {
    "Data"
  }
  render_html_grid(cells, nrow = nr + 1L, nhead = 1L, summary = summary)
}
