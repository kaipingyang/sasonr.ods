# ODS table helpers: the column and header tables of an ODS table template.
#
# The table itself is the S7 `sas_ods_table` (R/ods_classes.R); these helpers
# build its `cols` and `header` tibbles (the `sas_ods_cols()` /
# `sas_ods_header()` constructors call them).  `ods_table_roles` lists the
# column roles.

ods_table_roles <- c("class", "stat", "var", "label")

# The tibble of `cols`, as tibble::tibble() makes it (NULL columns dropped,
# length-one columns recycled), built with new_tibble(): a procedure makes one
# column table per statistic and variable, and tibble()'s checks and splicing
# cost ~0.2 ms each (most of the time of a PROC MEANS step)
ods_new_tibble <- function(cols) {
  cols <- cols[!vapply(cols, is.null, NA)]
  n <- vctrs::vec_size_common(!!!cols)
  tibble::new_tibble(vctrs::vec_recycle_common(!!!cols, .size = n), nrow = n)
}

ods_cols <- function(
  name = character(),
  label = NA_character_,
  format = list(NULL),
  hidden = FALSE,
  role = "stat",
  var = NA_character_,
  stat = NA_character_,
  info = list(NULL)
) {
  n <- length(name)
  ods_new_tibble(list(
    name = name,
    label = vctrs::vec_recycle(label, n),
    format = vctrs::vec_recycle(format, n),
    hidden = vctrs::vec_recycle(hidden, n),
    role = vctrs::vec_recycle(role, n),
    var = vctrs::vec_recycle(var, n),
    stat = vctrs::vec_recycle(stat, n),
    info = vctrs::vec_recycle(info, n)
  ))
}

ods_header <- function(
  level = integer(),
  text = list(),
  span = integer(),
  columns = list(),
  role = character()
) {
  ods_new_tibble(list(
    level = as.integer(level),
    text = text,
    span = as.integer(span),
    columns = columns,
    role = role
  ))
}
