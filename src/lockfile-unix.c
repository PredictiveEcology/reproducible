
#include <R.h>
#include <Rinternals.h>

#include <fcntl.h>
#include <errno.h>
#include <unistd.h>
#include <sys/time.h>
#include <signal.h>
#include <string.h>
#include <sys/stat.h>

#include "lockfile.h"

#define FILELOCK_INTERRUPT_INTERVAL 200

struct sigaction reproducible_old_sa;
struct itimerval reproducible_old_timer;

void reproducible__finalizer(SEXP x) {
  reproducible__list_t *ptr = (reproducible__list_t*) R_ExternalPtrAddr(x);

  if (!ptr) return;

  ptr->refcount -= 1;
  if (!ptr->refcount) {
    close(ptr->file);
    reproducible__list_remove(ptr->path);
  }

  R_ClearExternalPtr(x);
}

void reproducible__alarm_callback (int signum) {
  /* Restore signal handler */
  sigaction(SIGALRM, &reproducible_old_sa, 0);
  /* Restore timer state */
  setitimer(ITIMER_REAL, &reproducible_old_timer, 0);
}

int reproducible__interruptible(int filedes, struct flock *lck,
			    const char *c_path,
			    int c_exclusive, int c_timeout) {

  struct itimerval timer;
  struct sigaction sa;
  int timeleft = c_timeout;
  int ret = 1;

  while (c_timeout < 0 || timeleft > 0) {

    /* If block forever, then always use the interrupt interval,
       If timeout and just a little time left, use that. */

    int waitnow = FILELOCK_INTERRUPT_INTERVAL;
    if (c_timeout >= 0 && timeleft < FILELOCK_INTERRUPT_INTERVAL) {
      waitnow = timeleft;
    }

    timer.it_value.tv_sec = waitnow / 1000;
    timer.it_value.tv_usec = (waitnow % 1000) * 1000;
    timer.it_interval.tv_sec = 0;
    timer.it_interval.tv_usec = 0;

    memset(&sa, 0, sizeof (sa));
    sa.sa_handler = &reproducible__alarm_callback;
    sigaction(SIGALRM, &sa, &reproducible_old_sa);

    setitimer(ITIMER_REAL, &timer, &reproducible_old_timer);
    ret = fcntl(filedes, F_SETLKW, lck);

    /* We need to remove the timer here, to avoid getting a signal
       later. A later signal may kill the R process. */
    timer.it_value.tv_sec = 0;
    timer.it_value.tv_usec = 0;
    timer.it_interval.tv_sec = 0;
    timer.it_interval.tv_usec = 0;
    setitimer(ITIMER_REAL, &timer, 0);

    /* If ret != -1, then we have the lock, return.
       If -1, but not EINTR, then a real error happened. */
    if (ret != -1) { ret = 0; break; }
    /* NFS: the file was deleted by its holder (unlock(remove = TRUE)); start over */
    if (errno == ESTALE) { ret = 2; break; }
    if (ret == -1 && errno != EINTR) {
      error("Can't lock file `%s`: %s.", c_path, strerror(errno));
    }

    /* Otherwise, need to wait, check for interrupts, and start over */
    R_CheckUserInterrupt();
    timeleft -= FILELOCK_INTERRUPT_INTERVAL;
  }

  return ret;
}

struct reproducible__interruptible_data {
  int filedes;
  struct flock *lck;
  const char *c_path;
  int c_exclusive;
  int c_timeout;
  int ret;
};

SEXP reproducible__interruptible_body(void *data) {
  struct reproducible__interruptible_data *d = data;
  d->ret = reproducible__interruptible(d->filedes, d->lck, d->c_path,
				   d->c_exclusive, d->c_timeout);
  return R_NilValue;
}

/* Close the file if an error or an interrupt jumps out of the wait */
void reproducible__interruptible_cleanup(void *data, Rboolean jump) {
  struct reproducible__interruptible_data *d = data;
  if (jump) close(d->filedes);
}

/* Is the open file `filedes` the file now at `path`? */
static int reproducible__same_file(int filedes, const char *path) {
  struct stat open_st, path_st;
  if (fstat(filedes, &open_st) == -1) {
    error("Can't stat lock file `%s`: %s.", path, strerror(errno));
  }
  if (stat(path, &path_st) == -1) return 0;
  return open_st.st_dev == path_st.st_dev && open_st.st_ino == path_st.st_ino;
}

SEXP reproducible_lock(SEXP path, SEXP exclusive, SEXP timeout) {
  struct flock lck;
  const char *c_path = CHAR(STRING_ELT(path, 0));
  int c_exclusive = LOGICAL(exclusive)[0];
  int c_timeout = INTEGER(timeout)[0];
  int filedes, ret;

  /* Check if this file was already locked. */
  reproducible__list_t *node = reproducible__list_find(c_path);
  if (node) {
    if ((c_exclusive && node->exclusive) ||
	(!c_exclusive && !node->exclusive)) {
      return reproducible__make_lock_handle(node);
    } else if (c_exclusive) {
      error("File `%s` already has a shared lock.", c_path);
    } else {
      error("File `%s` already has an exclusive lock.", c_path);
    }
  }

  lck.l_type = c_exclusive ? F_WRLCK : F_RDLCK;
  lck.l_whence = SEEK_SET;
  lck.l_start = 0;
  lck.l_len = 0;

  for (;;) {
    filedes = open(c_path, O_RDWR | O_CREAT, S_IRUSR | S_IWUSR);
    if (filedes == -1) {
      error("Can't open lock file `%s`: %s.", c_path, strerror(errno));
    }

    /* One shot only? Do not block if cannot lock */
    if (c_timeout == 0) {
      ret = fcntl(filedes, F_SETLK, &lck);
      if (ret == -1) {
        int err = errno;
        close(filedes);
        if (err == EAGAIN || err == EACCES) {
          return R_NilValue;
        }
        /* NFS: the file was deleted by its holder (unlock(remove = TRUE)); start over */
        if (err == ESTALE) continue;
        error("Can't lock file `%s`: %s.", c_path, strerror(err));
      }

    } else {
      struct reproducible__interruptible_data d = {
        filedes, &lck, c_path, c_exclusive, c_timeout, 1
      };
      SEXP cont = PROTECT(R_MakeUnwindCont());
      R_UnwindProtect(reproducible__interruptible_body, &d,
                      reproducible__interruptible_cleanup, &d, cont);
      UNPROTECT(1);
      ret = d.ret;
    }

    /* The file was deleted while we waited (ESTALE on NFS): start over */
    if (ret == 2) {
      close(filedes);
      continue;
    }

    /* Failed to acquire the lock? */
    if (ret) {
      close(filedes);
      return R_NilValue;
    }

    /* The holder before us may have deleted the file (unlock(remove = TRUE)) while we
       waited, so our lock is on a file that is no longer at `path`, and a newcomer may
       lock the new one. Only a lock on the file now at `path` counts: else start over.
       The timeout restarts for the new attempt. */
    if (reproducible__same_file(filedes, c_path)) {
      return reproducible__list_add(c_path, filedes, c_exclusive);
    }
    close(filedes);
  }
}

SEXP reproducible_unlock(SEXP lock, SEXP remove) {
  void *ptr = R_ExternalPtrAddr(VECTOR_ELT(lock, 0));
  const char *c_path;
  reproducible__list_t *node;
  int c_remove = LOGICAL(remove)[0];

  if (!ptr) return ScalarLogical(1);

  c_path = CHAR(STRING_ELT(VECTOR_ELT(lock, 1), 0));
  node = reproducible__list_find(c_path);

  /* It has to be there.... */
  if (node) {
    node->refcount -= 1;
    if (!node->refcount) {
      /* Delete while still holding the lock: a waiter then finds the file gone and
         starts over on a new one (see reproducible_lock()) */
      if (c_remove && node->exclusive) unlink(c_path);
      close(node->file);
      reproducible__list_remove(c_path);
    }
  }

  R_ClearExternalPtr(VECTOR_ELT(lock, 0));

  return ScalarLogical(1);
}

SEXP reproducible_is_unlocked(SEXP lock) {
  void *ptr = R_ExternalPtrAddr(VECTOR_ELT(lock, 0));
  if (ptr) {
    const char *c_path = CHAR(STRING_ELT(VECTOR_ELT(lock, 1), 0));
    int inlist = reproducible__list_find(c_path) != 0;
    return ScalarLogical(! inlist);
  } else {
    return ScalarLogical(1);
  }
}
