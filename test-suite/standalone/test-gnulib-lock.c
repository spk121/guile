/* Copyright 2026 Free Software Foundation, Inc.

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
   License along with Guile.  If not, see <https://www.gnu.org/licenses/>.  */

#include <config.h>
#include "glthread/lock.h"

#include <assert.h>

gl_lock_define_initialized (static, mutex)
gl_rwlock_define (extern, rwlock)
gl_rwlock_define_initialized (, rwlock)

static int count;

static void
exercise_locks (void)
{
  for (int i = 0; i < 10000; i++)
    {
      gl_lock_lock (mutex);
      gl_rwlock_wrlock (rwlock);
      count++;
      gl_rwlock_unlock (rwlock);
      gl_lock_unlock (mutex);
    }
}

#if USE_POSIX_THREADS
# include <pthread.h>

static void *
thread_main (void *arg)
{
  exercise_locks ();
  return arg;
}
#endif

int
main (void)
{
  gl_lock_define (, dynamic_mutex)
  assert (glthread_lock_init (&dynamic_mutex) == 0);
  assert (glthread_lock_lock (&dynamic_mutex) == 0);
  assert (glthread_lock_unlock (&dynamic_mutex) == 0);
  assert (glthread_lock_destroy (&dynamic_mutex) == 0);

#if USE_POSIX_THREADS
  pthread_t threads[4];
  for (int i = 0; i < 4; i++)
    if (pthread_create (&threads[i], NULL, thread_main, NULL) != 0)
      abort ();
  for (int i = 0; i < 4; i++)
    if (pthread_join (threads[i], NULL) != 0)
      abort ();
  gl_rwlock_rdlock (rwlock);
  assert (count == 40000);
#else
  exercise_locks ();
  gl_rwlock_rdlock (rwlock);
  assert (count == 10000);
#endif
  gl_rwlock_unlock (rwlock);
  return 0;
}
