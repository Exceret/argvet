#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <string.h>

/* ------------------------------------------------------------------------- */
/* Writeback operator table                                                  */
/* ------------------------------------------------------------------------- */

/*
 * Calls that can mutate the frame `expr` runs in, or that can hide such a
 * mutation from a purely syntactic scan.  This table must stay in sync with
 * WRITEBACK_OPS in R/utils.R.
 *
 * Dispatch on the first byte first: most operator names start with a
 * different character, so the common case performs a single switch and at
 * most a couple of strcmp() calls on short, ASCII, nul-terminated strings.
 */
static Rboolean is_writeback_op(const char *name) {
  switch (name[0]) {
  case '<':
    return strcmp(name, "<-") == 0 || strcmp(name, "<<-") == 0;
  case '=':
    return strcmp(name, "=") == 0;
  case '-':
    return strcmp(name, "->") == 0 || strcmp(name, "->>") == 0;
  case ':':
    return strcmp(name, ":=") == 0;
  case 'a':
    return strcmp(name, "assign") == 0 || strcmp(name, "attach") == 0;
  case 'd':
    return strcmp(name, "delayedAssign") == 0 ||
           strcmp(name, "detach") == 0 || strcmp(name, "do.call") == 0;
  case 'e':
    return strcmp(name, "environment<-") == 0 || strcmp(name, "eval") == 0 ||
           strcmp(name, "evalq") == 0 || strcmp(name, "eval.parent") == 0 ||
           strcmp(name, "eval_tidy") == 0 || strcmp(name, "eval_bare") == 0 ||
           strcmp(name, "exec") == 0;
  case 'f':
    return strcmp(name, "for") == 0;
  case 'g':
    return strcmp(name, "get") == 0 || strcmp(name, "get0") == 0;
  case 'i':
    return strcmp(name, "inject") == 0;
  case 'l':
    return strcmp(name, "list2env") == 0 ||
           strcmp(name, "lockBinding") == 0 || strcmp(name, "local") == 0;
  case 'm':
    return strcmp(name, "makeActiveBinding") == 0 ||
           strcmp(name, "match.fun") == 0;
  case 'p':
    return strcmp(name, "parent.env<-") == 0 || strcmp(name, "parse") == 0;
  case 'r':
    return strcmp(name, "rm") == 0 || strcmp(name, "remove") == 0;
  case 's':
    return strcmp(name, "source") == 0 || strcmp(name, "sys.source") == 0;
  case 'u':
    return strcmp(name, "unlockBinding") == 0;
  default:
    return FALSE;
  }
}

/* ------------------------------------------------------------------------- */
/* Call head resolution                                                      */
/* ------------------------------------------------------------------------- */

/*
 * Resolve the function name a call head refers to.
 *
 * A symbol `f` resolves to "f".  A namespaced call such as `pkg::f` or
 * `pkg:::f` resolves to "f".  Everything else (a computed head like `f()`,
 * a literal, NULL, ...) has no static name and yields R_NilValue.
 *
 * The result is a CHARSXP owned by `head`, so it needs no protection as long
 * as `head` is reachable.  All callers keep `head` protected.
 */
static SEXP call_name_internal(SEXP head) {
  if (TYPEOF(head) == SYMSXP)
    return PRINTNAME(head);

  if (TYPEOF(head) == LANGSXP) {
    /* Exactly two arguments, i.e. `pkg::name`: [op, pkg, name]. */
    SEXP args = CDR(head);
    if (args != R_NilValue && CDR(args) != R_NilValue &&
        CDR(CDR(args)) == R_NilValue) {
      SEXP op = CAR(head);
      if (TYPEOF(op) == SYMSXP) {
        const char *op_name = CHAR(PRINTNAME(op));
        if (strcmp(op_name, "::") == 0 || strcmp(op_name, ":::") == 0) {
          SEXP target = CAR(CDR(args));
          if (TYPEOF(target) == SYMSXP)
            return PRINTNAME(target);
        }
      }
    }
  }

  return R_NilValue;
}

/* ------------------------------------------------------------------------- */
/* Writeback scan                                                            */
/* ------------------------------------------------------------------------- */

/*
 * Conservative recursive scan.  TRUE means "assume `expr` may write back", so
 * the safe path is used.
 *
 * It intentionally has false positives (an assignment inside `quote()` or a
 * nested `function()`), because a false negative would let the fast path
 * mutate the caller's frame.  It mirrors the old R implementation node for
 * node: calls, pairlists, expressions and lists are traversed; every other
 * type is a leaf and is read-only.
 */
static Rboolean expr_need_writback_rec(SEXP expr) {
  switch (TYPEOF(expr)) {
  case LANGSXP: {
    SEXP head = CAR(expr);
    SEXP name = call_name_internal(head);
    if (name != R_NilValue && is_writeback_op(CHAR(name)))
      return TRUE;

    /* `expr[[1L]]` can itself be a call, e.g. `f()(x)`. */
    if (TYPEOF(head) == LANGSXP && expr_need_writback_rec(head))
      return TRUE;

    /* Arguments: everything after the head. */
    for (SEXP p = CDR(expr); p != R_NilValue; p = CDR(p)) {
      if (expr_need_writback_rec(CAR(p)))
        return TRUE;
    }
    return FALSE;
  }

  case LISTSXP: {
    for (SEXP p = expr; p != R_NilValue; p = CDR(p)) {
      if (expr_need_writback_rec(CAR(p)))
        return TRUE;
    }
    return FALSE;
  }

  case EXPRSXP:
  case VECSXP: {
    R_xlen_t n = XLENGTH(expr);
    for (R_xlen_t i = 0; i < n; i++) {
      if (expr_need_writback_rec(VECTOR_ELT(expr, i)))
        return TRUE;
    }
    return FALSE;
  }

  default:
    return FALSE;
  }
}

/* ------------------------------------------------------------------------- */
/* .Call entry points                                                        */
/* ------------------------------------------------------------------------- */

/*
 * C_call_name: R-level `call_name()`.
 *
 * Exported to R via the registration table in src/init.c.
 *
 * @param head A call head (normally `expr[[1L]]`) or any other R object.
 * @return A length-one character vector with the resolved name, or NULL.
 */
SEXP C_call_name(SEXP head) {
  SEXP name = call_name_internal(head);
  if (name == R_NilValue)
    return R_NilValue;

  SEXP out = PROTECT(Rf_ScalarString(name));
  UNPROTECT(1);
  return out;
}

/*
 * C_expr_need_writback: R-level `expr_need_writback()`.
 *
 * Exported to R via the registration table in src/init.c.
 *
 * @param expr An unevaluated R expression.
 * @return A length-one logical vector: TRUE when `expr` may write back.
 */
SEXP C_expr_need_writback(SEXP expr) {
  return Rf_ScalarLogical(expr_need_writback_rec(expr) ? TRUE : FALSE);
}
