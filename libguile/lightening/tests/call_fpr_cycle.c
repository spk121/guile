#include "test.h"

/* Pass two double arguments to a call with their registers swapped, so
   that moving the arguments into place is a cycle: F0 must go to the
   second argument register while F1 goes to the first.  The parallel
   move then has to save one of the floating-point sources in a
   temporary register (the BEING_MOVED case of move_one).  */

static double
check (double a, double b)
{
  ASSERT(a == 2.5);
  ASSERT(b == 1.25);
  return a * 10 + b;
}

static void
run_test(jit_state_t *j, uint8_t *arena_base, size_t arena_size)
{
  jit_begin(j, arena_base, arena_size);
  size_t align = jit_enter_jit_abi(j, 0, 0, 0);
  jit_load_args_2(j, jit_operand_fpr (JIT_OPERAND_ABI_DOUBLE, JIT_F0),
                  jit_operand_fpr (JIT_OPERAND_ABI_DOUBLE, JIT_F1));

  jit_calli_2(j, check,
              jit_operand_fpr (JIT_OPERAND_ABI_DOUBLE, JIT_F1),
              jit_operand_fpr (JIT_OPERAND_ABI_DOUBLE, JIT_F0));
  jit_retval_d(j, JIT_F0);
  jit_leave_jit_abi(j, 0, 0, align);
  jit_retr_d(j, JIT_F0);

  size_t size = 0;
  void* ret = jit_end(j, &size);

  double (*f)(double, double) = ret;
  ASSERT(f(1.25, 2.5) == 26.25);
}

int
main (int argc, char *argv[])
{
  return main_helper(argc, argv, run_test);
}
