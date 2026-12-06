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
#' @seealso [`call_name()`], [`WRITEBACK_OPS`]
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

#' Calls That May Write Back to the Evaluation Frame
#'
#' A character vector of call names that the writeback scan treats as
#' potentially mutating, or as able to hide a mutation from a syntactic scan.
#' Anything absent from this vector is treated as read-only *within the
#' expression itself*. The same table is compiled into `src/utils.c`; the two
#' copies must stay in sync.
#'
#' @format A character vector of call names.
#'
#' @seealso [`expr_need_writback()`]
#'
#' @export
#'
#' @examples
#' WRITEBACK_OPS
# fmt: table
WRITEBACK_OPS <- c(
  "<-"           , "="             , "<<-"               ,
  "->"           , "->>"           , ":="                ,
  "assign"       , "rm"            , "remove"            ,
  "list2env"     , "delayedAssign" , "makeActiveBinding" ,
  "lockBinding"  , "unlockBinding" , "environment<-"     ,
  "parent.env<-" , "attach"        , "detach"            ,
  "eval"         , "evalq"         , "eval.parent"       ,
  "eval_tidy"    , "eval_bare"     , "inject"            ,
  "exec"         , "do.call"       , "parse"             ,
  "source"       , "sys.source"    , "local"             ,
  "get"          , "get0"          , "match.fun"         ,
  "for"
)
