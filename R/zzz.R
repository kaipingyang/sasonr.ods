# Loading the package: the ODS layer uses the shared value semantics of
# sasonr.functions, the language helpers of sasonr.lang, and S7.

#' @import sasonr.functions
#' @import sasonr.lang
#' @import S7
#' @noRd
NULL

# Register the S7 methods defined in this package (print and as.data.frame
# for the S7 classes) with the base generics.
.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}
