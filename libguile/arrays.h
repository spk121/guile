#ifndef SCM_ARRAY_H
#define SCM_ARRAY_H

/* Copyright 1995-1997,1999-2001,2004,2006,2008-2010,2012,2018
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



#include "libguile/numbers.h"
#include "libguile/print.h"



/* Multidimensional arrays. Woo hoo!
   Also see ....
 */

#define SCM_VALIDATE_ARRAY(pos, v) \
  do { \
    SCM_ASSERT (SCM_HEAP_OBJECT_P (v) \
                && scm_is_true (scm_array_p (v, SCM_UNDEFINED)), \
                v, pos, FUNC_NAME); \
  } while (0)

/* The largest permitted array rank.  The rank is stored from bit 17 of
   an array's first word (see SCM_I_ARRAY_NDIM); this limit keeps the
   top bit of that word clear even when it is 32 bits wide.  */
#define SCM_ARRAY_RANK_MAX 16383

/* Array bounds, increments and element offsets are int64_t on every
   platform.  Unlike ssize_t, that may hold any negative value, not just
   -1.  Their magnitude is limited to SCM_ARRAY_INDEX_MAX, the largest
   value of a signed integer as wide as size_t, which is enough for an
   offset to reach any element of a backing store.  */
#if SCM_SIZEOF_SIZE_T == 4
#define SCM_ARRAY_INDEX_MAX INT32_MAX
#elif SCM_SIZEOF_SIZE_T == 8
#define SCM_ARRAY_INDEX_MAX INT64_MAX
#else
#error sizeof(size_t) is not 4 or 8.
#endif

/** Arrays */

SCM_API SCM scm_make_array (SCM fill, SCM bounds);
SCM_API SCM scm_make_typed_array (SCM type, SCM fill, SCM bounds);

SCM_API SCM scm_shared_array_root (SCM ra);
SCM_API SCM scm_shared_array_offset (SCM ra);
SCM_API SCM scm_shared_array_increments (SCM ra);

SCM_API SCM scm_make_shared_array (SCM oldra, SCM mapfunc, SCM dims);
SCM_API SCM scm_transpose_array (SCM ra, SCM args);
SCM_API SCM scm_array_contents (SCM ra, SCM strict);
SCM_API SCM scm_array_slice (SCM ra, SCM indices);
SCM_API SCM scm_array_cell_ref (SCM ra, SCM indices);
SCM_API SCM scm_array_cell_set_x (SCM ra, SCM b, SCM indices);

SCM_API SCM scm_list_to_array (SCM ndim, SCM lst);
SCM_API SCM scm_list_to_typed_array (SCM type, SCM ndim, SCM lst);

SCM_API size_t scm_c_array_rank (SCM ra);
SCM_API SCM scm_array_rank (SCM ra);

SCM_API int scm_is_array (SCM obj);
SCM_API SCM scm_array_p (SCM v, SCM unused);
SCM_INTERNAL SCM scm_array_p_2 (SCM);

SCM_API int scm_is_typed_array (SCM obj, SCM type);
SCM_API SCM scm_typed_array_p (SCM v, SCM type);

SCM_API size_t scm_c_array_length (SCM ra);
SCM_API SCM scm_array_length (SCM ra);

SCM_API SCM scm_array_dimensions (SCM ra);
SCM_API SCM scm_array_type (SCM ra);
SCM_API SCM scm_array_type_code (SCM ra);
SCM_API SCM scm_array_in_bounds_p (SCM v, SCM args);

SCM_API SCM scm_c_array_ref_1 (SCM v, int64_t idx0);
SCM_API SCM scm_c_array_ref_2 (SCM v, int64_t idx0, int64_t idx1);

SCM_API void scm_c_array_set_1_x (SCM v, SCM obj, int64_t idx0);
SCM_API void scm_c_array_set_2_x (SCM v, SCM obj, int64_t idx0, int64_t idx1);

SCM_API SCM scm_array_ref (SCM v, SCM args);
SCM_API SCM scm_array_set_x (SCM v, SCM obj, SCM args);
SCM_API SCM scm_array_to_list (SCM v);

typedef struct scm_t_array_dim
{
  int64_t lbnd;
  int64_t ubnd;
  int64_t inc;
} scm_t_array_dim;

/* internal. */

/* An array object stores three words for each of its dimensions.  Where
   a word is 64 bits wide, they are a scm_t_array_dim.  Where a word is
   32 bits wide, the three fields are stored as int32_t instead, which
   can hold any value up to SCM_ARRAY_INDEX_MAX in magnitude.  Assigning
   an int64_t to such a field discards its upper bits, so code that
   stores a bound or an increment must first make sure that it is within
   SCM_ARRAY_INDEX_MAX.  */
#if SCM_SIZEOF_SIZE_T == 4
typedef struct scm_t_internal_array_dim_32
{
  int32_t lbnd;
  int32_t ubnd;
  int32_t inc;
} scm_t_internal_array_dim_32;
typedef scm_t_internal_array_dim_32 scm_t_internal_array_dim;
#else
typedef scm_t_array_dim scm_t_internal_array_dim;
#endif

#define SCM_I_ARRAYP(a)	    SCM_TYP16_PREDICATE (scm_tc7_array, a)
#define SCM_I_ARRAY_NDIM(x)  ((size_t) (SCM_CELL_WORD_0 (x)>>17))
#define SCM_I_ARRAY_V(a)    SCM_CELL_OBJECT_1 (a)
#define SCM_I_ARRAY_BASE(a) ((size_t) SCM_CELL_WORD_2 (a))
#define SCM_I_ARRAY_DIMS(a) \
  ((scm_t_internal_array_dim *) SCM_CELL_OBJECT_LOC (a, 3))
#define SCM_I_ARRAY_SET_V(a, v)       SCM_SET_CELL_OBJECT_1(a, v)
#define SCM_I_ARRAY_SET_BASE(a, base) SCM_SET_CELL_WORD_2(a, base)

/* See the array cases in system/vm/assembler.scm. */

static inline SCM
scm_i_raw_array (int ndim)
{
  return scm_words (((scm_t_bits) ndim << 17) + scm_tc7_array,
                    3 + (uint32_t)ndim*3);
}

SCM_INTERNAL SCM scm_i_make_array (int ndim);
SCM_INTERNAL int scm_i_print_array (SCM array, SCM port, scm_print_state *pstate);
SCM_INTERNAL SCM scm_i_shap2ra (SCM args);
SCM_INTERNAL int64_t scm_i_array_set_row_major_incs (SCM ra, SCM bounds);
SCM_INTERNAL int scm_i_array_descriptor_valid_p (SCM ra, int64_t *lo,
                                                 int64_t *hi);

SCM_INTERNAL void scm_init_arrays (void);

#endif  /* SCM_ARRAYS_H */
