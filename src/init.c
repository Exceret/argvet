#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>
#include <stdlib.h> // for NULL

/* .Call entry points.  Each declaration must match the definition in the
   corresponding C file and the arity in CallEntries below. */
extern SEXP C_validate_args(SEXP, SEXP, SEXP);
extern SEXP C_call_name(SEXP);
extern SEXP C_expr_need_writback(SEXP);

static const R_CallMethodDef CallEntries[] = {
    {"C_validate_args", (DL_FUNC)&C_validate_args, 3},
    {"C_call_name", (DL_FUNC)&C_call_name, 1},
    {"C_expr_need_writback", (DL_FUNC)&C_expr_need_writback, 1},
    {NULL, NULL, 0}};

void R_init_argvet(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
