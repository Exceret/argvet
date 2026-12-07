#' @title Validate and Transform the Caller's Arguments In Place
#'
#' @description
#' `make_arg_validator()` is a function factory: it takes an unquoted
#' expression written in terms of argument names and returns a *validator*.
#' When the validator is called from inside another function, it evaluates the
#' expression against that function's arguments and **writes any changed
#' values back into the calling frame**, so the function body keeps using
#' plain `x`, `color`, `size` ... with no list to unpack.
#'
#' @param expr An unquoted R expression, usually a `{ ... }` block. Symbols are
#'   resolved against the target frame's bindings and assignments inside the
#'   expression update those bindings. Lexical scoping applies: helpers,
#'   constants and attached packages visible from the target frame remain
#'   visible, while package functions should be called with `::`. The target
#'   frame's `...` is forwarded, so `rlang::check_dots_empty()`,
#'   `...length()` and `..1` behave as in the calling function.
#' @param writeback Logical. If `TRUE` (the default), `expr` is evaluated in a
#'   child of the target frame and changed values are written back afterwards.
#'   If `FALSE`, `expr` is evaluated directly in the target frame when the
#'   writeback scan finds no assignment-like calls (fast path). Passing `FALSE`
#'   for an expression that may write back is unsafe, so a warning is issued
#'   and the safe path is used. See "Fast path option".
#'
#' @useDynLib argvet, .registration = TRUE
#'
#' @return A validator: `function(env = rlang::caller_env(n), n = 1L)`.
#'   `n` selects the target frame (`1` = the function that called the
#'   validator, `2` = its caller, ...); `env` overrides it with an explicit
#'   environment. The validator returns `invisible(NULL)`; its effect is the
#'   modification of bindings in the target frame.
#'
#' @details
#' ## What happens when the validator runs
#'
#' 1. Every binding of the target frame (except `...`) is captured and its
#'    promise forced, so lazy defaults are evaluated first.
#' 2. `expr` is evaluated in a child environment holding those bindings.
#' 3. Each captured variable whose value changed is assigned back into the
#'    target frame, provided the binding still exists there.
#'
#' Variables created by `expr` from scratch are **not** copied out: the
#' validator updates existing arguments and locals, it never adds new ones.
#' The caller's objects are never modified in place; a changed variable is
#' rebound to a new value.
#'
#' If the target frame is the global environment (for example the validator
#' was called at top level, or `n` exceeds the call depth), a warning is
#' signalled before the global variables are modified.
#'
#' ## Errors
#' Errors from `expr` propagate unchanged, so classed conditions can be caught
#' with `tryCatch()`. An argument without a default that was never supplied
#' fails with `"argument \"x\" is missing, with no default"`.
#'
#' @section Fast path option:
#' With `writeback = FALSE`, or `options(argvet.check_writeback = TRUE)`,
#' `expr` is scanned for assignments when the validator is constructed. If none
#' are found, the validator evaluates `expr` directly in the target frame:
#' no child environment, no capture, no write-back. Only promises that `expr`
#' touches are forced. The scan is conservative (`for`, `assign()`,
#' `list2env()`, `eval()`, `do.call()` ... count as writes) but syntactic, so
#' it cannot see through called functions or `eval(parse(...))`. It also makes
#' `environment()` inside `expr` return the target frame. The option is
#' `FALSE` by default.
#'
#' @examples
#' # ---- 1. Check only ------------------------------------------------------
#' validate_add <- make_arg_validator({
#'   if (!is.numeric(x) || length(x) != 1L) {
#'     rlang::abort("`x` must be a single number.", call = NULL)
#'   }
#'   if (!is.numeric(y) || length(y) != 1L) {
#'     rlang::abort("`y` must be a single number.", call = NULL)
#'   }
#' }, writeback = FALSE)
#'
#' add <- function(x, y) {
#'   validate_add()
#'   x + y
#' }
#' add(1, 2)
#' #> [1] 3
#' tryCatch(add("a", 2), error = function(cnd) conditionMessage(cnd))
#' #> [1] "`x` must be a single number."
#'
#' # ---- 2. Coerce: arguments are updated in place ---------------------------
#' validate_ratio <- make_arg_validator({
#'   numerator <- as.numeric(numerator)
#'   denominator <- as.numeric(denominator)
#'   if (denominator == 0) {
#'     rlang::abort("`denominator` must not be zero.", call = NULL)
#'   }
#' })
#'
#' ratio <- function(numerator, denominator) {
#'   validate_ratio()
#'   numerator / denominator
#' }
#' ratio("3", 2)
#' #> [1] 1.5
#'
#' # ---- 3. Share one validator between several functions --------------------
#' validate_draw <- make_arg_validator({
#'   color <- match.arg(color, c("red", "green", "blue"))
#'   size <- max(size, 1)
#' })
#'
#' draw_point <- function(x, y, color = "red", size = 0) {
#'   validate_draw()
#'   sprintf("point (%s, %s) color=%s size=%s", x, y, color, size)
#' }
#' draw_point(1, 2, color = "green", size = 0)
#' #> [1] "point (1, 2) color=green size=1"
#'
#' # ---- 4. New variables are not copied out ---------------------------------
#' validate_scale <- make_arg_validator({
#'   span <- max(x) - min(x)
#'   x <- (x - min(x)) / span
#' })
#'
#' scale01 <- function(x) {
#'   validate_scale()
#'   exists("span", inherits = FALSE)
#'   x
#' }
#' scale01(c(0, 5, 10))
#' #> [1] 0.0 0.5 1.0
#'
#' # ---- 5. Validate an explicit environment ---------------------------------
#' validate_opts <- make_arg_validator({
#'   name <- trimws(name)
#'   threads <- as.integer(threads)
#' })
#'
#' opts <- list2env(list(name = "  model  ", threads = "4"))
#' validate_opts(opts)
#' opts$name
#' #> [1] "model"
#' opts$threads
#' #> [1] 4
#'
#' # ---- 6. Target a higher frame with `n` -----------------------------------
#' validate_name <- make_arg_validator({
#'   name <- trimws(name)
#' })
#'
#' prepare <- function() validate_name(n = 2L) # the caller of `prepare()`
#'
#' greet <- function(name) {
#'   prepare()
#'   paste("hello", name)
#' }
#' greet("  Ann ")
#' #> [1] "hello Ann"
#'
#' # ---- 7. Classed conditions can be caught ---------------------------------
#' validate_n <- make_arg_validator({
#'   if (!is.numeric(n)) {
#'     rlang::abort("`n` must be numeric.", class = "rpkgkit_bad_n", call = NULL)
#'   }
#' })
#'
#' count_up <- function(n) {
#'   validate_n()
#'   seq_len(n)
#' }
#' tryCatch(count_up("a"), rpkgkit_bad_n = function(cnd) "caught a classed error")
#' #> [1] "caught a classed error"
#'
#' # ---- 8. `...` is forwarded to `expr` -------------------------------------
#' validate_no_dots <- make_arg_validator({
#'   rlang::check_dots_empty()
#' }, writeback = FALSE)
#'
#' strict <- function(x, ...) {
#'   validate_no_dots()
#'   x
#' }
#' strict(1)
#' #> [1] 1
#' tryCatch(strict(1, 2), rlib_error_dots_nonempty = function(cnd) "dots seen")
#' #> [1] "dots seen"
#'
#' @export
make_arg_validator <- function(expr, writeback = TRUE) {
  expr <- substitute(expr)

  # TRUE from the scan means "keep the safe path".
  if (isFALSE(writeback) || isTRUE(getOption("argvet.check_writeback"))) {
    if (expr_need_writback(expr)) {
      rlang::warn(c(
        x = "The expression may write back to the caller's frame, so the fast path (`writeback = FALSE`) is disabled."
      ))
      writeback <- TRUE
    } else {
      writeback <- FALSE
    }
  }

  fn <- function(env = rlang::caller_env(n), n = 1L) {
    if (!(is.numeric(n) && length(n) == 1L && !is.na(n) && n >= 1)) {
      rlang::abort("`n` must be a single number >= 1.")
    }
    if (writeback && identical(env, globalenv())) {
      rlang::warn(c(
        "The target frame is the global environment.",
        i = "Global variables will be modified; call the validator from inside a function or adjust `n`."
      ))
    }
    invisible(.Call(C_validate_args, expr, env, writeback))
  }
  class(fn) <- "Argvet"
  attr(fn, "expr") <- expr
  attr(fn, "writeback") <- writeback
  fn
}
