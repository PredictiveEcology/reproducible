
#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>

#ifdef _WIN32
#include <windows.h>
#endif

SEXP reproducible_lock(SEXP path, SEXP exclusive, SEXP timeout);
SEXP reproducible_unlock(SEXP lock, SEXP remove);
SEXP reproducible_is_unlocked(SEXP lock);

/* ------------------------------------------------------------------ */
/* INTERNALS */

typedef struct reproducible__list_s {
  char *path;
  int refcount;
  int exclusive;
#ifdef _WIN32
  HANDLE file;
#else
  int file;
#endif
  struct reproducible__list_s *next;
} reproducible__list_t;


#ifdef _WIN32
SEXP reproducible__list_add(const char *path, HANDLE file, int exclusive);
#else
SEXP reproducible__list_add(const char *path, int file, int exclusive);
#endif

SEXP reproducible__make_lock_handle(reproducible__list_t *node);
void reproducible__list_remove(const char *path);
reproducible__list_t *reproducible__list_find(const char *path);
void reproducible__finalizer(SEXP x);
