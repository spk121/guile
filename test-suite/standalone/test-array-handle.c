/* Copyright 2026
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
# include <config.h>
#endif

/* Make sure the assertions are tested.  */
#undef NDEBUG

#include <libguile.h>

#include <assert.h>

/* The out-parameters of the element accessors are each optional.  */
static void
test_optional_outputs (void)
{
  scm_t_array_handle h;
  size_t off, len;
  ssize_t inc;
  SCM bv = scm_c_make_bitvector (5, SCM_BOOL_F);
  SCM v = scm_c_make_vector (5, SCM_BOOL_F);

  len = 0, inc = 0;
  scm_bitvector_elements (bv, &h, NULL, &len, &inc);
  assert (len == 5 && inc == 1);
  scm_array_handle_release (&h);

  off = 99;
  scm_bitvector_elements (bv, &h, &off, NULL, NULL);
  assert (off == 0);
  scm_array_handle_release (&h);

  inc = 0;
  scm_vector_elements (v, &h, NULL, &inc);
  assert (inc == 1);
  scm_array_handle_release (&h);

  len = 0;
  scm_vector_elements (v, &h, &len, NULL);
  assert (len == 5);
  scm_array_handle_release (&h);
}

static void
tests (void *data, int argc, char **argv)
{
  test_optional_outputs ();
}

int
main (int argc, char *argv[])
{
  scm_boot_guile (argc, argv, tests, NULL);
  return 0;
}
