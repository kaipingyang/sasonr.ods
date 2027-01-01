# Shared column heading line splitting for listing and HTML layouts.
# Internal functions of sasonr.ods (also used by the core SQL listing).

# A column header wider than its column is split in two at an underscore
# (kept on the first line) or a blank, choosing the split with the shortest
# longer line (the later one on ties); the column is widened to what remains.
sql_header_lines <- function(h, width) {
  n <- nchar(h)
  if (n <= width) {
    return(list(lines = h, width = width))
  }
  # a label with blanks wraps word by word at the width of the column or of
  # its longest word ("Number of Physical Observations" over 12: three
  # lines); on two lines, at the blank that gives the shortest longer line
  # ("Age / 3" over 6: "Age" and "/ 3")
  if (grepl(" ", h, fixed = TRUE) && !grepl("_", h, fixed = TRUE) && width > 0L) {
    return(sql_balance_two(sql_word_wrap(h, width), h))
  }
  ch <- strsplit(h, "")[[1]]
  best <- NULL
  for (i in seq_len(n - 1L)) {
    # a leading underscore is not a split point
    if (i == 1L && ch[i] == "_") {
      next
    }
    if (ch[i] == "_") {
      cand <- c(substr(h, 1L, i), substr(h, i + 1L, n))
    } else if (ch[i] == " ") {
      cand <- c(substr(h, 1L, i - 1L), substr(h, i + 1L, n))
    } else {
      next
    }
    m <- max(nchar(cand))
    if (is.null(best) || m <= best$m) best <- list(m = m, lines = cand)
  }
  if (!is.null(best)) {
    return(list(lines = best$lines, width = max(width, best$m)))
  }
  list(lines = h, width = n)
}

# A heading wrapped on two lines (`r`, sql_word_wrap()) split instead at the
# blank of `h` that gives the shortest longer line; when several blanks give
# it and the word wrap is not one of them, the split is not known (fail
# loud).
sql_balance_two <- function(r, h) {
  if (length(r$lines) != 2L) {
    return(r)
  }
  bl <- gregexpr(" ", h, fixed = TRUE)[[1]]
  n <- nchar(h)
  m <- pmax(bl - 1L, n - bl)
  best <- bl[m == min(m)]
  greedy <- nchar(r$lines[1]) + 1L
  if (greedy %in% best) {
    return(r)
  }
  if (length(best) > 1L) {
    abort_unsupported(paste0("the PROC SQL heading '", h, "' (where it is split)"))
  }
  list(
    lines = c(substr(h, 1L, best - 1L), substr(h, best + 1L, n)),
    width = r$width
  )
}

# A label with blanks wrapped word by word (at blanks only) at the width of
# the column or of its longest word, whichever is wider.
sql_word_wrap <- function(h, width) {
  w <- strsplit(h, " ", fixed = TRUE)[[1]]
  if (any(!nzchar(w))) {
    abort_unsupported(paste0("the PROC SQL heading '", h, "' (several blanks in a row)"))
  }
  lim <- max(width, nchar(w))
  lines <- character()
  cur <- ""
  for (x in w) {
    if (!nzchar(cur)) {
      cur <- x
    } else if (nchar(cur) + 1L + nchar(x) <= lim) {
      cur <- paste(cur, x)
    } else {
      lines <- c(lines, cur)
      cur <- x
    }
  }
  list(lines = c(lines, cur), width = lim)
}
