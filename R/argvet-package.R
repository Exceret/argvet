# nocov start

#' @title Reusable Argument Validators Evaluated in the Caller's Frame
#'
#' @description Builds validator functions from a block of code. When called,
#' a validator collects the arguments and local variables of the calling
#' function, evaluates the block in a child environment, and returns the
#' possibly normalised values as a named list. Validation logic can be
#' defined once and shared across many functions.
#'
#' @section License:
#' Apache License (>= 2)
#'
#' @docType package
#' @name argvet-package
#' @aliases argvet
#' @keywords internal
#'
"_PACKAGE"

.onLoad <- function(libname, pkgname) {
  op <- options()
  defaults <- list(argvet.check_writeback = FALSE)
  toset <- !(names(defaults) %in% names(op))
  if (any(toset)) {
    options(defaults[toset])
  }
  invisible()
}

## usethis namespace: start
## usethis namespace: end
NULL

# nocov end
