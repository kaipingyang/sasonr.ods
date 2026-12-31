# Text helpers of the ODS package.

# Lines as the text log shows them: each element split at "\n".  An element
# of PUT output (`put`) is always written: an empty element is an empty line
# and a trailing "\n" ends with an empty line (a PUT line whose values are
# blank).  An empty element of a message is no line (an empty line inside an
# element is kept).  No element is NA (an internal error).
log_split_lines <- function(x, put = rep(FALSE, length(x))) {
  x <- as.character(x)
  if (anyNA(x)) {
    rlang::abort("log_split_lines(): an NA log line.", .internal = TRUE)
  }
  x[put] <- paste0(x[put], "\n")
  parts <- strsplit(x, "\n", fixed = TRUE)
  list(lines = unlist(parts) %||% character(), put = rep(put, lengths(parts)))
}

log_html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# Wrapping and centering helpers shared with the log and SQL output paths
# (spec 29 phase A3: pure text/output functions with explicit inputs).
# Break a log message into lines of at most LINESIZE columns at blanks (SAS
# continues on lines indented by `indent`, the width of the message prefix).
# Each word but the last is written with the blank after it, so a line that
# goes on holds at most LINESIZE - 1 columns of text; the last word may end
# in column LINESIZE.
log_wrap <- function(text, indent = 6L, ls = 132L) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  n <- length(words)
  lines <- character(n)
  n_out <- 0L
  cur <- ""
  for (k in seq_len(n)) {
    w <- words[k]
    cand <- if (nzchar(cur)) paste(cur, w) else w
    if (nchar(cand) + (k < n) > ls && nzchar(cur)) {
      n_out <- n_out + 1L
      lines[n_out] <- cur
      cur <- paste0(strrep(" ", indent), w)
    } else {
      cur <- cand
    }
  }
  lines[n_out + 1L] <- cur
  lines[seq_len(n_out + 1L)]
}

html_center <- function(o) if (isTRUE(o$center_set)) isTRUE(o$center) else TRUE
