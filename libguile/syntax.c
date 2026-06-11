/* Copyright 2017-2018,2021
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

#include "alist.h"
#include "eval.h"
#include "gsubr.h"
#include "keywords.h"
#include "modules.h"
#include "pairs.h"
#include "ports.h"
#include "srcprop.h"
#include "threads.h"
#include "variable.h"
#include "vectors.h"

#include "syntax.h"



/* Syntax objects have a fixed type tag word followed by a number of
   fields:
     - The expression
     - A wrap (optional)
     - A module (optional)
     - A source (optional)

   The expression is always present.  Whether the other fields are
   present is encoded in flag bits in the tag word.  A syntax object
   that is missing a field does not allocate a cell for it, which
   reduces memory pressure on the GC: e.g. a syntax object with no
   source needs only 4 words, one with neither source nor module needs 3
   words, and one with none of source, module, or wrap needs only 2
   words.

   Two encodings coexist:

   - The fixed layout, used by syntax objects in compiled object files
     and detected by the absence of COMPACT_LAYOUT_FLAG.  In this layout
     the expression, wrap, and module are always at words 1, 2, and 3.
     The source field was added to syntax objects in Guile 3.0.6; if
     present its word is at index 4 and HAS_SOURCE_WORD_FLAG is set in
     the tag.  Older syntax objects don't have the source field.

   - The compact layout, marked by COMPACT_LAYOUT_FLAG.  Here the
     expression is at word 1, and the wrap, module, and source words
     follow in that order but only when their corresponding flag
     (HAS_WRAP_WORD_FLAG, HAS_MODULE_WORD_FLAG, HAS_SOURCE_WORD_FLAG) is
     set.  An absent field has no allocated word; the index of a present
     field is therefore 2 plus the number of present optional fields
     that precede it.  */
#define HAS_SOURCE_WORD_FLAG 0x0100
#define HAS_WRAP_WORD_FLAG   0x0200
#define HAS_EMPTY_WRAP_FLAG  0x0400
#define HAS_MODULE_WORD_FLAG 0x0800
#define COMPACT_LAYOUT_FLAG  0x1000

enum syntax_word
{
  TAG_WORD,
  EXPR_WORD,
  /* Before the compact layout, these were the fixed indices of the
     wrap, module, and source words.  In the compact layout the actual
     indices are computed from the presence flags; see
     syntax_field_index.  */
  WRAP_WORD,
  MODULE_WORD,
  SOURCE_WORD,
  WORD_COUNT
};

/* The empty wrap is by far the most used wrap.  Indeed, every datum
   read from read-syntax will use the empty wrap.

   Instead of keeping an allocated cell that hold a shared object, we
   instead compare the wrap object passed to `make-syntax' against this
   object.  If it matches, we don't allocate a cell for the wrap object
   but instead tag the type of object with HAS_EMPTY_WRAP_FLAG.  */
static SCM the_scm_empty_wrap;

static size_t
syntax_field_index_compact (scm_t_bits tag, enum syntax_word field)
{
  size_t index = (size_t) EXPR_WORD;

  if (tag & HAS_WRAP_WORD_FLAG)
    {
      index++;
      if (field == WRAP_WORD)
        return index;
    }
  else if (field == WRAP_WORD)
    return 0;

  if (tag & HAS_MODULE_WORD_FLAG)
    {
      index++;
      if (field == MODULE_WORD)
        return index;
    }
  else if (field == MODULE_WORD)
    return 0;

  if (tag & HAS_SOURCE_WORD_FLAG)
    {
      index++;
      if (field == SOURCE_WORD)
        return index;
    }
  else if (field == SOURCE_WORD)
    return 0;

  return 0;
}

static size_t
syntax_field_index_linear (scm_t_bits tag, enum syntax_word field)
{
  if (field == SOURCE_WORD && !(tag & HAS_SOURCE_WORD_FLAG))
    return 0;
  return (size_t) field;
}

/* Return the cell index of the optional field FIELD (one of WRAP_WORD,
   MODULE_WORD, or SOURCE_WORD) in the syntax object OBJ, or 0 if the
   field is absent.  Index 0 (the tag) is never a valid field index, so
   it doubles as the "absent" marker.  */
static size_t
syntax_field_index (SCM obj, enum syntax_word field)
{
  scm_t_bits tag = SCM_CELL_WORD (obj, TAG_WORD);

  if (tag & COMPACT_LAYOUT_FLAG)
    return syntax_field_index_compact (tag, field);

  return syntax_field_index_linear (tag, field);
}

static SCM
syntax_field_word_or_false (SCM obj, enum syntax_word field)
{
  size_t index = syntax_field_index (obj, field);
  if (index == 0)
    return SCM_BOOL_F;
  return SCM_CELL_OBJECT (obj, index);
}

int
scm_is_syntax (SCM x)
{
  return SCM_HAS_TYP7 (x, scm_tc7_syntax);
}

#define SCM_VALIDATE_SYNTAX(pos, scm) \
  SCM_I_MAKE_VALIDATE_MSG2 (pos, scm, scm_is_syntax, "syntax object")

SCM_DEFINE (scm_syntax_p, "syntax?", 1, 0, 0,
            (SCM obj),
	    "Return @code{#t} if the argument @var{obj} is a syntax object,\n"
            "else @code{#f}.")
#define FUNC_NAME s_scm_syntax_p
{
  return scm_from_bool (scm_is_syntax (obj));
}
#undef FUNC_NAME

static SCM
sourcev_to_props (SCM v)
{
  SCM props = scm_acons (scm_sym_line, scm_c_vector_ref (v, 1),
                         scm_acons (scm_sym_column, scm_c_vector_ref (v, 2),
                                    SCM_EOL));
  if (scm_is_true (scm_c_vector_ref (v, 0)))
    props = scm_acons (scm_sym_filename, scm_c_vector_ref (v, 0), props);
  return props;
}

static SCM
props_to_sourcev (SCM props)
{
  SCM v = scm_c_make_vector (3, SCM_BOOL_F);
  scm_c_vector_set_x (v, 0, scm_assq_ref (props, scm_sym_filename));
  scm_c_vector_set_x (v, 1, scm_assq_ref (props, scm_sym_line));
  scm_c_vector_set_x (v, 2, scm_assq_ref (props, scm_sym_column));
  return v;
}

SCM_DEFINE (scm_make_syntax, "make-syntax", 3, 1, 0,
	    (SCM exp, SCM wrap, SCM module, SCM source),
	    "Make a new syntax object.")
#define FUNC_NAME s_scm_make_syntax
{
  scm_t_bits tag = scm_tc7_syntax | COMPACT_LAYOUT_FLAG;
  size_t word_count = 1 + EXPR_WORD; /* tag + expression */

  if (SCM_UNBNDP (source))
    source = scm_source_properties (exp);

  if (scm_is_pair (source))
    source = props_to_sourcev (source);

  if (scm_is_vector (source))
    {
      tag |= HAS_SOURCE_WORD_FLAG;
      word_count++;
    }

  if (scm_is_eq (wrap, the_scm_empty_wrap))
    {
      tag |= HAS_EMPTY_WRAP_FLAG;
    }
  else if (scm_is_true (wrap))
    {
      tag |= HAS_WRAP_WORD_FLAG;
      word_count++;
    }

  if (scm_is_true (module))
    {
      tag |= HAS_MODULE_WORD_FLAG;
      word_count++;
    }

  /* Allocating all words, no need for compactness.  */
  if (word_count == WORD_COUNT)
    {
      SCM ret = scm_words (scm_tc7_syntax | HAS_SOURCE_WORD_FLAG, WORD_COUNT);
      SCM_SET_CELL_OBJECT (ret, EXPR_WORD, exp);
      SCM_SET_CELL_OBJECT (ret, WRAP_WORD, wrap);
      SCM_SET_CELL_OBJECT (ret, MODULE_WORD, module);
      SCM_SET_CELL_OBJECT (ret, SOURCE_WORD, source);
      return ret;
    }

  SCM ret = scm_words (tag, word_count);
  SCM_SET_CELL_OBJECT (ret, EXPR_WORD, exp);

  if (tag & HAS_WRAP_WORD_FLAG)
    SCM_SET_CELL_OBJECT (ret, syntax_field_index_compact (tag, WRAP_WORD),
                         wrap);

  if (tag & HAS_MODULE_WORD_FLAG)
    SCM_SET_CELL_OBJECT (ret, syntax_field_index_compact (tag, MODULE_WORD),
                         module);

  if (tag & HAS_SOURCE_WORD_FLAG)
    SCM_SET_CELL_OBJECT (ret, syntax_field_index_compact (tag, SOURCE_WORD),
                         source);

  return ret;
}
#undef FUNC_NAME

SCM_DEFINE (scm_syntax_expression, "syntax-expression", 1, 0, 0,
	    (SCM obj),
	    "Return the expression contained in the syntax object @var{obj}.")
#define FUNC_NAME s_scm_syntax_expression
{
  SCM_VALIDATE_SYNTAX (1, obj);
  return SCM_CELL_OBJECT (obj, EXPR_WORD);
}
#undef FUNC_NAME

SCM_DEFINE (scm_syntax_wrap, "syntax-wrap", 1, 0, 0,
	    (SCM obj),
	    "Return the wrap contained in the syntax object @var{obj}.")
#define FUNC_NAME s_scm_syntax_wrap
{
  SCM_VALIDATE_SYNTAX (1, obj);
  scm_t_bits tag = SCM_CELL_WORD (obj, TAG_WORD);
  if (tag & HAS_EMPTY_WRAP_FLAG)
    return the_scm_empty_wrap;
  return syntax_field_word_or_false (obj, WRAP_WORD);
}
#undef FUNC_NAME

SCM_DEFINE (scm_syntax_module, "syntax-module", 1, 0, 0,
	    (SCM obj),
	    "Return the module info contained in the syntax object @var{obj}.")
#define FUNC_NAME s_scm_syntax_module
{
  SCM_VALIDATE_SYNTAX (1, obj);
  return syntax_field_word_or_false (obj, MODULE_WORD);
}
#undef FUNC_NAME

SCM_DEFINE (scm_syntax_source, "syntax-source", 1, 0, 0,
	    (SCM obj),
	    "Return the source properties for syntax object @var{obj}, as\n"
            "an alist possibly containing the keys @code{filename},\n"
            "@code{line}, and @code{column}.  Return @code{#f} if no\n"
            "source properties are available.")
#define FUNC_NAME s_scm_syntax_source
{
  SCM_VALIDATE_SYNTAX (1, obj);
  SCM src = syntax_field_word_or_false (obj, SOURCE_WORD);
  if (scm_is_vector (src))
    src = sourcev_to_props (src);
  return src;
}
#undef FUNC_NAME

SCM_DEFINE (scm_syntax_sourcev, "syntax-sourcev", 1, 0, 0,
	    (SCM obj),
	    "Return the source location information for syntax object\n"
            "@var{obj}, as a vector of @code{#(@var{filename} @var{line}\n"
            "@var{column})}, or @code{#f} if no source properties are\n"
            "available.")
#define FUNC_NAME s_scm_syntax_sourcev
{
  SCM_VALIDATE_SYNTAX (1, obj);
  SCM src = syntax_field_word_or_false (obj, SOURCE_WORD);
  if (scm_is_null (src) || scm_is_pair (src))
    src = props_to_sourcev (src);
  return src;
}
#undef FUNC_NAME

static SCM print_syntax_var;

static void
init_print_syntax_var (void)
{
  print_syntax_var =
    scm_c_private_variable ("system syntax", "print-syntax");
}

void
scm_i_syntax_print (SCM obj, SCM port, scm_print_state *pstate)
{
  static scm_i_pthread_once_t once = SCM_I_PTHREAD_ONCE_INIT;
  scm_i_pthread_once (&once, init_print_syntax_var);
  scm_call_2 (scm_variable_ref (print_syntax_var), obj, port);
}

void
scm_init_syntax ()
{
  the_scm_empty_wrap = scm_cons (SCM_EOL, SCM_EOL);

  scm_c_define ("syntax-empty-wrap", the_scm_empty_wrap);

#include "syntax.x"
}

