/* Copyright 1995-2004,2006,2008-2014,2018
     Free Software Foundation, Inc.

   This file is part of Guile.

   Guile is free software: you can redistribute it and/or modify it
   under the terms of the GNU Lesser General Public License as published
   by the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   Guile is distributed in the hope that it will be useful, but WITHOUT
   ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
   FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Lesser General Public
   License for more details.

   You should have received a copy of the GNU Lesser General Public
   License along with Guile.  If not, see
   <https://www.gnu.org/licenses/>.  */



#ifdef HAVE_CONFIG_H
#  include <config.h>
#endif

#include <assert.h>
#include <stdio.h>
#include <errno.h>
#include <intprops.h>
#include <string.h>
#include <stdlib.h>
#include <unistd.h>

#include "arrays.h"
#include "async.h"
#include "atomics-internal.h"
#ifdef GUILE_DEBUG_MALLOC
#include "debug-malloc.h"
#endif
#include "deprecation.h"
#include "eval.h"
#include "hashtab.h"
#include "pairs.h"
#include "ports.h"
#include "smob.h"
#include "stackchk.h"
#include "stime.h"
#include "strings.h"
#include "struct.h"
#include "threads.h"
#include "vectors.h"

#include "gc.h"


/*
  INIT_MALLOC_LIMIT is the initial amount of malloc usage which will
  trigger a GC.
  
  After startup (at the guile> prompt), we have approximately 100k of
  alloced memory, which won't go away on GC. Let's set the init such
  that we get a nice yield on the next allocation:
*/
#define SCM_DEFAULT_INIT_MALLOC_LIMIT 200*1024
#define SCM_DEFAULT_MALLOC_MINYIELD 40

/* #define DEBUGINFO */




/* See `scm_gc_thread_ensure_allocation_limit()' for the rationale of
   volatile accesses for the thread heap allocation limits.  */
static inline SCM
load_current_allocation_limits (void)
{
  volatile SCM *thread_limits = &SCM_I_CURRENT_THREAD->heap_allocation_limits;
  return *thread_limits;
}

static inline void
store_current_allocation_limits (SCM limits)
{
  volatile SCM *thread_limits = &SCM_I_CURRENT_THREAD->heap_allocation_limits;
  *thread_limits = limits;
}

/* Allocation limits are per-thread, however they do introduce some
   overhead due to the TLS accesses.  For the common case of a process
   without any limit, we want to avoid this overhead.  Therefore, this
   global counter is used just for that.  When a thread push a limit,
   this counter is incremented and vice-verca when popped.  */
static uintmax_t limit_count;

void
scm_gc_thread_ensure_allocation_limit (uintmax_t size)
{
  /* To avoid looking up the current allocation limit, which is a TLS,
     we rely on a global counter shared by thread.  This is much cheaper
     and can be inlined accross CU thanks to LTO.

     Also, we really want this load to have a RELAXED memory ordering
     (same for the RMW operations to it), instead of SEQ-CST, given no
     synchronizations are needed across threads.  Fortunately for us, on
     the x86 family, these are the same for the load operations, which
     is the fast-path we want to optimize.  */
  if (SCM_LIKELY (0 == scm_atomic_ref_uintmax (&limit_count)))
    return;

  SCM limit_list = load_current_allocation_limits ();

  /* Because the previous `limit_count' is a heuristic, we need to
     double check if a limit was set for this thread.  */
  if (SCM_LIKELY (scm_is_null (limit_list)))
    return;

  /* Disable any allocation limit for this thread.  This is necessary
     because allocations might be done while checking the allocation
     limit (e.g. scm_difference), thus this function needs to be
     re-entrant.

     We will restore the list at the end of the function.  However, for
     this to work properly, we need to use volatile accesses on the
     thread heap allocation limits.  Otherwise, the compiler could
     decide to only keep one of the store.

     Furthermore, the compiler barriers are also necassary to avoid
     re-ordering the statements (which can do GC allocations) between
     the stores.

     In theory, a SEQ-CST store could be used instead, but using
     volatile accesses is less heavy.  */
  store_current_allocation_limits (SCM_EOL);
  scm_i_compiler_barrier ();

  assert (scm_is_pair (limit_list));

  SCM bytes_left = scm_car (limit_list);
  int oom = 0;

  SCM wanted_bytes = scm_from_uintmax (size);

  bytes_left = scm_difference (bytes_left, wanted_bytes);

  /* If OOM is about to be raised, disable the limit to avoid recursion
     for future allocations.  */
  if (SCM_UNLIKELY (scm_is_true (scm_negative_p (bytes_left))))
    oom = 1;

  SCM_SETCAR (limit_list, bytes_left);

  /* Again the compiler barrier is necessary to avoid re-ordering.  See
     the first barrier for the rationale.  */
  scm_i_compiler_barrier ();
  store_current_allocation_limits (limit_list);

  if (SCM_UNLIKELY (oom))
    scm_report_out_of_memory ();
}

static void*
do_realloc (void *from, size_t new_size)
{
  scm_gc_register_allocation (new_size);
  return realloc (from, new_size);
}

static void*
do_calloc (size_t n, size_t size)
{
  scm_gc_register_allocation (size);
  return calloc (n, size);
}

static void*
do_gc_malloc (size_t size, const char *what)
{
  scm_gc_thread_ensure_allocation_limit (size);

  /* Ensure nonzero size to be compatible with always-nonzero return of
     glibc malloc.  */
  return GC_MALLOC (size ? size : sizeof (void *));
}

static void*
do_gc_malloc_atomic (size_t size, const char *what)
{
  scm_gc_thread_ensure_allocation_limit (size);

  return GC_MALLOC_ATOMIC (size ? size : sizeof (void *));
}

static void*
do_gc_realloc (void *from, size_t size, const char *what)
{
  scm_gc_thread_ensure_allocation_limit (size);

  // Some uses of scm_dynwind_deref_free depend on this leaving from
  // allocated on failure, i.e. don't use GC_REALLOCF here.
  return GC_REALLOC (from, size ? size : sizeof (void *));
}

static void
do_gc_free (void *ptr)
{
  GC_FREE (ptr);
}



/* Function for non-cell memory management.
 */

void *
scm_realloc (void *mem, size_t size)
{
  void *ptr;

  ptr = do_realloc (mem, size);

  if (ptr || size == 0)
    return ptr;

  /* Time is hard: trigger a full, ``stop-the-world'' GC, and try again.  */
  GC_gcollect_and_unmap ();

  ptr = do_realloc (mem, size);
  if (ptr)
    return ptr;

  scm_report_out_of_memory ();

  /* Not reached.  */
  return NULL;
}

void *
scm_malloc (size_t sz)
{
  return scm_realloc (NULL, sz);
}

/*
  Hmm. Should we use the C convention for arguments (i.e. N_ELTS,
  SIZEOF_ELT)? --hwn
 */
void *
scm_calloc (size_t sz)
{
  void * ptr;

  /*
    By default, try to use calloc, as it is likely more efficient than
    calling memset by hand.
   */
  ptr = do_calloc (sz, 1);
  if (ptr || sz == 0)
    return ptr;

  ptr = scm_realloc (NULL, sz);
  memset (ptr, 0x0, sz);
  return ptr;
}


char *
scm_strndup (const char *str, size_t n)
{
  const size_t l = strlen (str);
  if (l < n)
    n = l;

  size_t bn;
  SCM_I_CHECK_ADD (n, 1, &bn, __func__, NULL);
  char *dst = scm_malloc (bn);
  memcpy (dst, str, n);
  dst[n] = 0;
  return dst;
}

char *
scm_strdup (const char *str)
{
  const size_t n = strlen (str);
  size_t bn;
  SCM_I_CHECK_ADD (n, 1, &bn, __func__, NULL);
  char *dst = scm_malloc (bn);
  memcpy (dst, str, n);
  dst[n] = 0;
  return dst;
}



void
scm_gc_register_collectable_memory (void *mem, size_t size, const char *what)
{
  scm_gc_register_allocation (size);

#ifdef GUILE_DEBUG_MALLOC
  if (mem)
    scm_malloc_register (mem, what);
#endif
}


void
scm_gc_unregister_collectable_memory (void *mem, size_t size, const char *what)
{
  /* Nothing to do.  */
#ifdef GUILE_DEBUG_MALLOC
  if (mem)
    scm_malloc_unregister (mem);
#endif
}

/* Allocate SIZE bytes of memory whose contents should not be scanned
   for pointers (useful, e.g., for strings).  Note though that this
   memory is *not* cleared; be sure to initialize it to prevent
   information leaks.  */
void *
scm_gc_malloc_pointerless (size_t size, const char *what)
{
  return do_gc_malloc_atomic (size, what);
}

void *
scm_gc_malloc_pointerless_fast (size_t size)
{
  return do_gc_malloc_atomic (size, NULL);
}

void *
scm_gc_malloc (size_t size, const char *what)
{
  return do_gc_malloc (size, what);
}

void *
scm_gc_malloc_fast (size_t size)
{
  return do_gc_malloc (size, NULL);
}

void *
scm_gc_calloc (size_t size, const char *what)
{
  /* `GC_MALLOC ()' always returns a zeroed buffer.  */
  return do_gc_malloc (size, what);
}

void *
scm_gc_realloc (void *mem, size_t old_size, size_t new_size, const char *what)
{
  return do_gc_realloc (mem, new_size, what);
}

void
scm_gc_free (void *mem, size_t size, const char *what)
{
  do_gc_free (mem);
}

char *
scm_gc_strndup (const char *str, size_t n, const char *what)
{
  char *dst = do_gc_malloc_atomic (n + 1, what);
  memcpy (dst, str, n);
  dst[n] = 0;
  return dst;
}

char *
scm_gc_strdup (const char *str, const char *what)
{
  return scm_gc_strndup (str, strlen (str), what);
}

void
scm_gc_thread_push_allocation_limit (SCM new_limit)
{
  SCM old_limit;
  uintmax_t c_limit;

  c_limit = scm_to_uintmax (new_limit);

  if (c_limit < 0)
    scm_out_of_range (__func__, new_limit);

  old_limit = load_current_allocation_limits ();

  /* This will remove any fractional part.  */
  new_limit = scm_from_uintmax (c_limit);

  store_current_allocation_limits (scm_cons (new_limit, old_limit));
  scm_atomic_inc_uintmax (&limit_count);
}

SCM
scm_gc_thread_pop_allocation_limit (void)
{
  SCM old_limit;

  scm_atomic_dec_uintmax (&limit_count);
  old_limit = load_current_allocation_limits ();
  store_current_allocation_limits (scm_cdr (old_limit));
  return scm_car (old_limit);
}
