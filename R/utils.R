#' Resolve the Function Name of a Call Head
#'
#' `call_name()` is the static part of the writeback scan. It resolves the head
#' of an R call to the name of the function being invoked. A bare symbol such
#' as `f` resolves to `"f"`, and a namespaced head such as `pkg::f` or
#' `pkg:::f` resolves to `"f"`. Anything computed at run time (for example
#' `f()(x)` or a literal) has no static name and returns `NULL`.
#'
#' The implementation is in C (`src/utils.c`) and is registered as a `.Call`
#' entry point in `src/init.c`; this R function is only a thin wrapper.
#'
#' @param head A call head, usually `expr[[1L]]` for a call. Any other object
#'   is accepted and yields `NULL`.
#'
#' @return A length-one character vector with the resolved function name, or
#'   `NULL` when the head cannot be resolved statically.
#'
#' @seealso [`expr_need_writback()`], which uses this helper while scanning an
#'   expression.
#'
#' @export
#'
#' @examples
#' call_name(quote(f))
#' call_name(quote(base::assign))
#' call_name(quote(base:::internal))
#' # computed heads have no static name
#' call_name(quote(f()(x)))
call_name <- function(head) {
  .Call(C_call_name, head)
}

#' Detect Whether an Expression May Write Back
#'
#' `expr_need_writback()` performs a conservative, purely syntactic scan of an
#' unevaluated expression. It returns `TRUE` when the expression contains a
#' call that can mutate the frame it runs in, or a call that can hide such a
#' mutation (`eval()`, `do.call()`, `assign()`, `list2env()` and friends).
#' `make_arg_validator()` uses the result to decide whether the fast,
#' no-child-environment path is safe.
#'
#' The scan intentionally over-approximates: an assignment inside `quote()` or
#' inside a nested `function()` still returns `TRUE`. A false positive only
#' costs performance, whereas a false negative could let the fast path modify
#' the caller's frame. The C implementation lives in `src/utils.c` and is
#' registered in `src/init.c`.
#'
#' @param expr An unevaluated R expression, normally the result of
#'   [`substitute()`].
#'
#' @return A length-one logical vector: `TRUE` when `expr` may write back and
#'   the safe path must be used, `FALSE` when it is read-only within the
#'   expression itself.
#'
#' @seealso [`call_name()`]
#'
#' @export
#'
#' @examples
#' expr_need_writback(quote(x + y))
#' expr_need_writback(quote(x <- as.numeric(x)))
#' expr_need_writback(quote(base::assign("x", 1)))
expr_need_writback <- function(expr) {
  .Call(C_expr_need_writback, expr)
}

#' Print Method for Argvet Validators
#' @param x A validator function created by [`make_arg_validator()`].
#' @param ... not used.
#' @return invisible(TRUE)
#' @examples
#' v <- make_arg_validator({stopifnot(x = 1)})
#' print(v)
#'
#' @export
print.Argvet <- function(x, ...) {
  message("\033[34m<Argvet>\033[39m")
  message("\033[34mExpression\033[39m")
  if (rlang::is_installed("cli")) {
    cli::cli_code(rlang::expr_text(attr(x, "expr")))
  } else {
    rlang::expr_print(attr(x, "expr"))
  }
  message("\033[34mWriteback:\033[39m ", attr(x, "writeback"))

  invisible(TRUE)
}
