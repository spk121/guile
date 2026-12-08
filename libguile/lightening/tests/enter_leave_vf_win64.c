#include "test.h"

/* In the Windows x64 ABI, XMM6-XMM15 are callee-saved in full: all 128
   bits, not just the low 64 bits that hold a double.  Check that JIT
   code that saves a callee-saved FPR with jit_enter_jit_abi, clobbers
   it, and restores it with jit_leave_jit_abi gives the caller back the
   whole register.  */

#if (defined(_WIN64) || defined(__CYGWIN__)) && defined(__x86_64__)

/* call_with_xmm6 (f, in, out): set XMM6 to the 128 bits at IN, call F,
   and store XMM6 at OUT, preserving the caller's XMM6.  F, IN and OUT
   arrive in RCX, RDX and R8.  56 bytes of frame keep the stack 16-byte
   aligned at the call and leave F its 32 bytes of shadow space.  */
extern void call_with_xmm6 (void (*f) (void), const uint64_t *in,
                            uint64_t *out);
__asm__ (".text\n"
         ".globl call_with_xmm6\n"
         "call_with_xmm6:\n"
         "  subq $56, %rsp\n"
         "  movdqu %xmm6, 32(%rsp)\n"
         "  movq %r8, 48(%rsp)\n"
         "  movdqu (%rdx), %xmm6\n"
         "  call *%rcx\n"
         "  movq 48(%rsp), %r8\n"
         "  movdqu %xmm6, (%r8)\n"
         "  movdqu 32(%rsp), %xmm6\n"
         "  addq $56, %rsp\n"
         "  ret\n");

static void
run_test(jit_state_t *j, uint8_t *arena_base, size_t arena_size)
{
  jit_begin(j, arena_base, arena_size);
  size_t align = jit_enter_jit_abi(j, 0, 1, 0);

  /* JIT_VF0 is XMM6.  Loading a double into it clears its high half.  */
  jit_movi_d(j, JIT_VF0, 42.0);

  jit_leave_jit_abi(j, 0, 1, align);
  jit_ret(j);

  size_t size = 0;
  void (*f)(void) = jit_end(j, &size);
  ASSERT(f);

  const uint64_t in[2] = { 0x0123456789abcdefULL, 0xfedcba9876543210ULL };
  uint64_t out[2] = { 0, 0 };
  call_with_xmm6(f, in, out);
  ASSERT(out[0] == in[0]);
  ASSERT(out[1] == in[1]);
}

#else

static void
run_test(jit_state_t *j, uint8_t *arena_base, size_t arena_size)
{
}

#endif

int
main (int argc, char *argv[])
{
  return main_helper(argc, argv, run_test);
}
