#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <Rversion.h> /* R_VERSION, R_Version() */
#include <limits.h>   /* INT_MAX */

static inline SEXP force_value(SEXP v, SEXP env) {
  if (TYPEOF(v) == PROMSXP)
    v = Rf_eval(v, env);
  return v;
}

/* Frame-only variable lookup, portable across R versions: returns the
   binding value (promise or active binding included) or R_UnboundValue.
   R >= 4.6.0 removed Rf_findVarInFrame from the public API; its approved
   replacements are R_existsVarInFrame() + R_getVar(). */
static SEXP frame_get(SEXP sym, SEXP env) {
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 6, 0)
  /* NB: R_existsVarInFrame() takes (env, symbol) -- environment first. */
  if (R_existsVarInFrame(env, sym))
    return R_getVar(sym, env, FALSE);
  return R_UnboundValue;
#else
  return Rf_findVarInFrame(env, sym);
#endif
}

/* Value of the `...` binding in env, or R_UnboundValue when the frame has no
   dots formal. Unlike frame_get() this never signals "argument is missing":
   an empty `...` is stored as R_MissingArg and has to be forwarded as such,
   otherwise the evaluator below would not find any dots at all. */
static SEXP frame_get_dots(SEXP env) {
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 6, 0)
  switch (R_GetBindingType(R_DotsSymbol, env)) {
  case R_BindingTypeUnbound:
    return R_UnboundValue;
  case R_BindingTypeMissing:
    return R_MissingArg;
  default:
    return R_getVar(R_DotsSymbol, env, FALSE);
  }
#else
  return Rf_findVarInFrame(env, R_DotsSymbol);
#endif
}

/* Must match the entry registered in src/init.c ("C_validate_args"). */
SEXP C_validate_args(SEXP expr, SEXP env, SEXP writeback) {
  if (TYPEOF(env) != ENVSXP)
    Rf_error("'env' must be an environment.");
  if (TYPEOF(writeback) != LGLSXP || XLENGTH(writeback) != 1)
    Rf_error("'writeback' must be a logical scalar.");

  /* Fast path: the construction-time scan established that `expr` does not
     assign, so evaluate directly in the target frame. NA keeps the safe path.
   */
  if (LOGICAL(writeback)[0] == FALSE) {
    Rf_eval(expr, env);
    return R_NilValue;
  }

  int nprot = 0;
  SEXP all = PROTECT(R_lsInternal3(env, TRUE, FALSE)); /* unsorted is enough */
  nprot++;
  R_xlen_t n_all = XLENGTH(all);

  /* Allocate for the upper bound; only the first k slots are used. */
  SEXP syms = PROTECT(Rf_allocVector(VECSXP, n_all));
  nprot++;
  SEXP vals =
      PROTECT(Rf_allocVector(VECSXP, n_all)); /* originals, never edited */
  nprot++;

  R_xlen_t k = 0;
  for (R_xlen_t i = 0; i < n_all; i++) {
    SEXP nm = STRING_ELT(all, i);
    SEXP sym = Rf_installTrChar(nm);
    if (sym == R_DotsSymbol)
      continue;

    SEXP v = frame_get(sym, env);
    if (v == R_UnboundValue)
      continue;
    if (v == R_MissingArg)
      Rf_error("argument \"%s\" is missing, with no default",
               Rf_translateChar(nm));
    v = force_value(v, env);

    SET_VECTOR_ELT(syms, k, sym);
    SET_VECTOR_ELT(vals, k, v);
    k++;
  }

  R_xlen_t hash_size = k > 29 ? k : 29;
  if (hash_size > INT_MAX)
    hash_size = INT_MAX;
  SEXP eval_env = PROTECT(R_NewEnv(env, TRUE, (int)hash_size));
  nprot++;
  for (R_xlen_t j = 0; j < k; j++)
    Rf_defineVar(VECTOR_ELT(syms, j), VECTOR_ELT(vals, j), eval_env);

  SEXP dots = frame_get_dots(env);
  if (dots != R_UnboundValue)
    Rf_defineVar(R_DotsSymbol, dots, eval_env);

  Rf_eval(expr, eval_env);

  /* Write changed values back into the target frame itself. Only names that
     were captured are considered, so variables created by `expr` are dropped.
   */
  for (R_xlen_t j = 0; j < k; j++) {
    SEXP sym = VECTOR_ELT(syms, j);

    SEXP nv = frame_get(sym, eval_env);
    if (nv == R_UnboundValue || nv == R_MissingArg) /* rm()'d or blanked */
      continue;
    nv = force_value(nv, eval_env);

    if (nv ==
        VECTOR_ELT(vals, j)) /* unchanged: leave the caller's binding alone */
      continue;
    if (frame_get(sym, env) == R_UnboundValue) /* must still exist in target */
      continue;

    Rf_defineVar(sym, nv, env);
  }

  UNPROTECT(nprot);
  return R_NilValue;
}