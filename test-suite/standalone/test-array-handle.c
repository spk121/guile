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

/* Positions passed to scm_array_handle_ref and scm_array_handle_set
   that are out of range must raise an error, never reach another
   element.  */

struct access
{
  scm_t_array_handle *h;
  int64_t pos;
  int set;
};

static SCM
access_body (void *data)
{
  struct access *a = data;
  if (a->set)
    {
      scm_array_handle_set (a->h, a->pos, scm_array_handle_ref (a->h, 0));
      return SCM_UNSPECIFIED;
    }
  return scm_array_handle_ref (a->h, a->pos);
}

static SCM
access_handler (void *data, SCM key, SCM args)
{
  return key;
}

/* Assert that accessing ARRAY at POS raises out-of-range.  */
static void
assert_out_of_range (SCM array, int64_t pos)
{
  scm_t_array_handle h;
  int set;

  scm_array_get_handle (array, &h);
  for (set = 0; set < 2; set++)
    {
      struct access a = { &h, pos, set };
      SCM key = scm_internal_catch (SCM_BOOL_T, access_body, &a,
                                    access_handler, NULL);
      assert (scm_is_eq (key, scm_from_utf8_symbol ("out-of-range")));
    }
  scm_array_handle_release (&h);
}

static SCM
offset_vector (SCM v)
{
  /* A view of V from its second element.  */
  return scm_make_shared_array
    (v, scm_c_eval_string ("(lambda (i) (list (+ i 1)))"),
     scm_list_1 (scm_from_int (2)));
}

static void
test_wrapping_positions (void)
{
  SCM v = scm_c_make_vector (3, SCM_BOOL_F);

  assert_out_of_range (v, -1);
  assert_out_of_range (v, -SCM_ARRAY_INDEX_MAX - 1);
  assert_out_of_range (offset_vector (v), -2);
  assert_out_of_range (offset_vector (v), -SCM_ARRAY_INDEX_MAX - 1);
}

static void
test_positions_past_the_end (void)
{
  SCM v = scm_c_make_vector (3, SCM_BOOL_F);

  assert_out_of_range (v, 3);
  assert_out_of_range (v, SCM_ARRAY_INDEX_MAX);
  assert_out_of_range (offset_vector (v), 2);
  assert_out_of_range (offset_vector (v), SCM_ARRAY_INDEX_MAX);
  assert_out_of_range (scm_c_make_bitvector (3, SCM_BOOL_F), 3);
  assert_out_of_range (scm_from_utf8_string ("abc"), 3);
}

static void
test_positions_wider_than_size_t (void)
{
  /* Where size_t is 32 bits wide, discarding the upper bits of these
     positions would leave the position of an element.  */
  SCM v = scm_c_make_vector (3, SCM_BOOL_F);
  int64_t two_to_the_32 = (int64_t) 1 << 32;

  assert_out_of_range (v, two_to_the_32);
  assert_out_of_range (v, two_to_the_32 + 1);
  assert_out_of_range (v, -two_to_the_32);
  assert_out_of_range (offset_vector (v), two_to_the_32);
  assert_out_of_range (offset_vector (v), -two_to_the_32);
  assert_out_of_range (v, INT64_MAX);
  assert_out_of_range (v, INT64_MIN);
}

static void
test_empty_vector_dimensions (void)
{
  /* The upper bound of an empty vector is -1, also where size_t is
     narrower than the bound.  */
  scm_t_array_handle h;

  scm_array_get_handle (scm_c_make_vector (0, SCM_BOOL_F), &h);
  assert (scm_array_handle_dims (&h)[0].lbnd == 0);
  assert (scm_array_handle_dims (&h)[0].ubnd == -1);
  scm_array_handle_release (&h);
}

static void
test_bytevector_positions (void)
{
  /* Without a check, POS * sizeof (double) wraps around to the
     position of element 1.  */
  assert_out_of_range (scm_make_f64vector (scm_from_int (3), SCM_UNDEFINED),
                       (int64_t) (SIZE_MAX / sizeof (double) + 2));
  assert_out_of_range (scm_make_c64vector (scm_from_int (3), SCM_UNDEFINED),
                       3);
}

static void
tests (void *data, int argc, char **argv)
{
  test_wrapping_positions ();
  test_positions_past_the_end ();
  test_positions_wider_than_size_t ();
  test_empty_vector_dimensions ();
  test_bytevector_positions ();
}

int
main (int argc, char *argv[])
{
  scm_boot_guile (argc, argv, tests, NULL);
  return 0;
}
