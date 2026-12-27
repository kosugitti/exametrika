#include <Rcpp.h>

// Native routines are reachable only through their registered symbol objects.
// Rcpp::init functions are called from the generated R_init_exametrika(), so
// this survives Rcpp::compileAttributes().
// [[Rcpp::init]]
void exametrika_force_symbols(DllInfo *dll) {
  R_forceSymbols(dll, TRUE);
}
