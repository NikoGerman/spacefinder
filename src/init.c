#include <stdlib.h>
#include <R_ext/Rdynload.h>
#include "spacefinder.h"

static const R_CallMethodDef call_methods[] = {
  {"C_enclose_points", (DL_FUNC) &enclose_points, 6},
  {NULL, NULL, 0}
};

void R_init_spacefinder(DllInfo *dll)
{
  R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
