
#include "lockfile.h"

static const R_CallMethodDef callMethods[]  = {
  { "reproducible_lock",        (DL_FUNC) &reproducible_lock,         3 },
  { "reproducible_unlock",      (DL_FUNC) &reproducible_unlock,       2 },
  { "reproducible_is_unlocked", (DL_FUNC) &reproducible_is_unlocked,  1 },
  { NULL, NULL, 0 }
};

void R_init_reproducible(DllInfo *dll) {
  R_registerRoutines(dll, NULL, callMethods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
