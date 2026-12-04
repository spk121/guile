/*
 * SPDX-License-Identifier: LGPL-3.0-or-later
 *
 * SPDX-FileCopyrightText: 2026 Olivier Dion <olivier.dion@polymtl.ca>
 */

#ifdef HAVE_CONFIG_H
# include <config.h>
#endif

#include <errno.h>
#include <poll.h>
#include <sched.h>
#include <sys/syscall.h>
#include <unistd.h>

#include "extensions.h"
#include "finalizers.h"
#include "gsubr.h"
#include "linux.h"
#include "numbers.h"
#include "posix.h"
#include "scmsigs.h"
#include "version.h"

struct scm_clone
{
  pid_t pid;
  int saved_errno;
  unsigned long cflags;
};

/* Like `do_fork`, but for `clone`.  */
static void *
do_clone (void *arg)
{
  struct scm_clone *clone_struct = arg;
  unsigned long flags;
  void *stack;
  int *parent_tid;
  unsigned long tls;
  int *child_tid;
  pid_t pid;

  /* Since we are using the raw `clone` syscall as explained below, this
     ensures correct operation. Quoting `man 2 clone`:

     In contrast to the glibc wrapper, the raw clone() system call
     accepts NULL as a stack argument (and clone3() likewise allows
     cl_args.stack to be NULL).  In this case, the child uses a
     duplicate of the parent's stack.  (Copy-on-write semantics ensure
     that the child gets separate copies of stack pages when either
     process modifies the stack.) In this case, for correct operation,
     the CLONE_VM option should not be specified. (If the child shares
     the parent's memory because of the use of the CLONE_VM flag, then
     no copy-on-write duplication occurs and chaos is likely to
     result.)  */
  flags = clone_struct->cflags & ~CLONE_VM;

  /* clone(2): The raw clone() system call corresponds more closely to
     fork(2) in that execution in the child continues from the point of
     the call.  As such, the fn and arg arguments of the clone() wrapper
     function are omitted.  */
  stack = NULL;
  parent_tid = NULL;
  child_tid = NULL;
  tls = 0;

  scm_run_atfork_prepare ();

  /* clone(2):

     On x86‐32, and several other common architectures (including score,
     ARM, ARM 64, PA‐RISC, arc, Power PC, xtensa, and MIPS), the order
     of the last two arguments is reversed:

     On the cris and s390 architectures, the order of the first two
     arguments is reversed.

     On the microblaze architecture, an additional argument is supplied.

     The argument‐passing conventions on blackfin, m68k, and sparc are
     different from the descriptions above.  For details, see the kernel
     (and glibc) source.  */
#if (defined(__s390__) || defined(__s390x__) || defined(__cris__))
  pid = syscall (SYS_clone, stack, flags, parent_tid, child_tid, tls);
#elif defined(__MICROBLAZE__)
  pid = syscall (SYS_clone, flags, stack, 0, parent_tid, child_tid, tls);
#elif defined(__m68k__) || defined(__sparc__) || defined(__sparc) || defined(__ADSPBLACKFIN__)
  pid = -1;
  errno = ENOSYS;               /* If someone needs support for these,
                                   please open an issue.  */
#else
  pid = syscall (SYS_clone, flags, stack, parent_tid, child_tid, tls);
#endif

  clone_struct->pid = pid;
  clone_struct->saved_errno = errno;

  if (pid == 0)
    scm_run_atfork_child ();
  else
    scm_run_atfork_parent ();

  if (pid == 0)
    {
      /* The child process must not share its sleep pipe with the
         parent.  Close it and create a new one.  */
      int err;
      scm_thread *t = SCM_I_CURRENT_THREAD;

      /* If `CLONE_FILES` is passed, this would effectively close the
         pipe for the parent as well, which we don't want.  */
      if ((flags & CLONE_FILES) == 0)
        {
          close (t->sleep_pipe[0]);
          close (t->sleep_pipe[1]);
        }
      err = pipe2 (t->sleep_pipe, O_CLOEXEC);
      if (err != 0)
        abort ();
    }

  return NULL;
}

SCM_DEFINE (scm_clone, "clone", 1, 0, 0,
            (SCM flags),
            "Create a child process with precise control over which pieces of\n"
            "nthe process execution context to share with it.\n"
            "Linux-specific.  Raise a @code{system-error} exception on error.\n"
            "See @code{clone(2)} for available @code{CLONE_*} flags.\n"
            "The return value is the process ID of the child, or @code{0} in the child.")
#define FUNC_NAME s_scm_clone
{
  struct scm_clone clone_struct =
    {
      .cflags = scm_to_ulong (flags)
    };

  scm_i_finalizer_pre_fork ();
  scm_i_signals_pre_fork ();

  scm_i_ensure_finalizer_quiescent ();
  scm_i_ensure_signal_quiescent ();

  scm_without_guile (do_clone, &clone_struct);

  scm_i_ensure_finalizer_quiescent ();
  scm_i_ensure_signal_quiescent ();

  scm_i_signals_post_fork ();
  scm_i_finalizer_post_fork ();

  if (clone_struct.pid == -1)
    {
      errno = clone_struct.saved_errno;
      SCM_SYSERROR;
    }

  return scm_from_long (clone_struct.pid);
}
#undef FUNC_NAME

struct scm_unshare
{
  int flags;
  int err;
  int saved_errno;
};

static void *
do_unshare (void *arg)
{
  struct scm_unshare *unshare_struct = arg;
  const int flags = unshare_struct->flags;
  const int mt_unsafe_flags = (CLONE_NEWUSER |
                               CLONE_THREAD |
                               CLONE_VM |
                               CLONE_SIGHAND);
  const int unshare_is_mt_unsafe = flags & mt_unsafe_flags;

  int err = unshare (flags);

  /* We have joined the Guile worker threads with `pthread_join' to
     reach quiescent state.  However, it it important to understand that
     joining the thread is done a synchronization in the kernel through
     a wakeup to a futex word.  That wakeup is done _before_ the task is
     removed from its namespace.  Thefore, there is a race window where
     we have joined the thread and yet the kernel still consider that
     the process is "multi-threaded".

     Therefore, if the call to `unshare' failed, we check if its dues to
     `EINVAL' and if there were flags that are MT unsafe.  In that case,
     we backoff and try again.

     This is not perfect.  Ideally, we would open pidfd handles with
     `pidfd_open (gettid (), PIDFD_THREAD)' for the worker threads and
     poll it with `POLLIN'.  */
  if (err && (errno == EINVAL) && unshare_is_mt_unsafe)
    {
      (void) poll (NULL, 0, 10);
      err = unshare (flags);
    }

  unshare_struct->err = err;
  unshare_struct->saved_errno = errno;

  return NULL;
}

SCM_DEFINE (scm_unshare, "unshare", 1, 0, 0,
            (SCM flags),
            "Disassociate parts of the process execution context\n"
            "Linux-specific.  Raise a @code{system-error} exception on error.\n"
            "See @code{unshare(2)} for available @code{CLONE_*} flags.\n"
            "The return value is unspecified.")
#define FUNC_NAME s_scm_unshare
{
  struct scm_unshare unshare_struct =
    {
      .flags = scm_to_int (flags),
    };

  scm_i_finalizer_pre_fork ();
  scm_i_signals_pre_fork ();

  scm_i_ensure_finalizer_quiescent ();
  scm_i_ensure_signal_quiescent ();

  scm_without_guile (do_unshare, &unshare_struct);

  scm_i_ensure_finalizer_quiescent ();
  scm_i_ensure_signal_quiescent ();

  scm_i_signals_post_fork ();
  scm_i_finalizer_post_fork ();

  if (unshare_struct.err)
    {
      errno = unshare_struct.saved_errno;
      SCM_SYSERROR;
    }

  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME


static void
scm_init_linux_builtins (void)
{
#include "linux.x"
}

void
scm_init_linux (void)
{
  scm_c_register_extension ("libguile-" SCM_EFFECTIVE_VERSION,
                            "scm_init_linux_builtins",
                            (scm_t_extension_init_func) scm_init_linux_builtins,
                            NULL);
}
