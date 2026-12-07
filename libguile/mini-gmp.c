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

/* First include our wrapper which may have modifications, but even before
 * that we need stdio.h to enable the prototype for mpz_out_str.
 */
#include <stdio.h>
#include "mini-gmp.h"

/* mpz_gcd in mini-gmp 6.2.1 passes a limb to mpz_tdiv_ui and stores the
   result with mpz_set_ui, both of which take unsigned long.  When limbs
   are wider than long, as on 64-bit Windows, the limb is truncated and
   the result is wrong: (gcd 1629235232907537429504 518601682895398502400)
   gave 1024 instead of 101376.  Rename that mpz_gcd and mpz_lcm, which
   calls it, and define fixed versions below.  mpz_gcd_ui still calls the
   original, but only with values that fit in unsigned long, for which it
   is correct.  */
void scm_i_mini_gmp_mpz_gcd_unfixed (mpz_t, const mpz_t, const mpz_t);
void scm_i_mini_gmp_mpz_lcm_unfixed (mpz_t, const mpz_t, const mpz_t);
#define mpz_gcd scm_i_mini_gmp_mpz_gcd_unfixed
#define mpz_lcm scm_i_mini_gmp_mpz_lcm_unfixed
#include "mini-gmp/mini-gmp.c"
#undef mpz_gcd
#undef mpz_lcm

void
mpz_gcd (mpz_t g, const mpz_t u, const mpz_t v)
{
  mpz_t tu, tv;
  mp_bitcnt_t uz, vz, gz;

  if (u->_mp_size == 0)
    {
      mpz_abs (g, v);
      return;
    }
  if (v->_mp_size == 0)
    {
      mpz_abs (g, u);
      return;
    }

  mpz_init (tu);
  mpz_init (tv);

  mpz_abs (tu, u);
  uz = mpz_make_odd (tu);
  mpz_abs (tv, v);
  vz = mpz_make_odd (tv);
  gz = GMP_MIN (uz, vz);

  if (tu->_mp_size < tv->_mp_size)
    mpz_swap (tu, tv);

  mpz_tdiv_r (tu, tu, tv);
  if (tu->_mp_size == 0)
    {
      mpz_swap (g, tv);
    }
  else
    for (;;)
      {
        int c;

        mpz_make_odd (tu);
        c = mpz_cmp (tu, tv);
        if (c == 0)
          {
            mpz_swap (g, tu);
            break;
          }
        if (c < 0)
          mpz_swap (tu, tv);

        if (tv->_mp_size == 1)
          {
            /* The fix: stay with limbs rather than unsigned long.  */
            mp_limb_t vl = tv->_mp_d[0];
            mp_limb_t ul;
            mp_limb_t *gp;

            mpz_tdiv_r (tu, tu, tv);
            ul = tu->_mp_size == 0 ? 0 : tu->_mp_d[0];
            gp = MPZ_REALLOC (g, 1);
            *gp = mpn_gcd_11 (ul, vl);
            g->_mp_size = *gp != 0;
            break;
          }
        mpz_sub (tu, tu, tv);
      }
  mpz_clear (tu);
  mpz_clear (tv);
  mpz_mul_2exp (g, g, gz);
}

void
mpz_lcm (mpz_t r, const mpz_t u, const mpz_t v)
{
  mpz_t g;

  if (u->_mp_size == 0 || v->_mp_size == 0)
    {
      r->_mp_size = 0;
      return;
    }

  mpz_init (g);

  mpz_gcd (g, u, v);
  mpz_divexact (g, u, g);
  mpz_mul (r, g, v);

  mpz_clear (g);
  mpz_abs (r, r);
}
