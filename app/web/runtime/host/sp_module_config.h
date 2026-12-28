// SPDX-License-Identifier: AGPL-3.0-or-later
// wasm2c runtime settings for every file that includes wasm-rt.h: the host module's generated C (its headers
// include this file first: scripts/build-runtime.sh adds the #include), wasm2c's runtime (sp_module_rt.c) and the
// wrapper (sp_module.c). The settings are here and not in compiler flags, so every build of the module uses them.
#ifndef SP_MODULE_CONFIG_H
#define SP_MODULE_CONFIG_H
#include <stddef.h>
#include <stdint.h>

#include "sp_thread.h"

// The generated C bounds-checks every read and write of the module's memory. wasm2c's alternative, guard pages,
// leaves them unchecked and catches the fault in a signal handler for the whole process. A plugin must not install
// one: the signal handlers belong to the application that loaded it.
#define WASM_RT_MEMCHECK_BOUNDS_CHECK 1
#define WASM_RT_USE_MMAP 1

// Maximum depth of nested calls inside the module. wasm2c's runtime traps when a call would go deeper. mruby also
// limits recursion itself, by raising errors that a program can rescue (SystemStackError, the parser's "nesting
// too deep"), and mruby's limits must trigger first. The deepest recursion they allow is converting a value nested
// to mruby's limit to a string, which nests about 2,500 calls in the module. SP_MODULE_CALL_DEPTH is several times
// that and catches recursion that mruby does not count. Choose it together with SP_THREAD_STACK_BYTES
// (sp_thread.h): this many calls must fit on the runtime thread's stack even if every frame were as large as the
// largest one. The interpreter loop has the largest frame, about 5 KB with clang on arm64, and the stack has room
// for twice that per call.
#ifndef SP_MODULE_CALL_DEPTH
#define SP_MODULE_CALL_DEPTH 12000
#endif
#define WASM_RT_MAX_CALL_STACK_DEPTH SP_MODULE_CALL_DEPTH

// Adds a, b and carry_in, stores the low 64 bits in *sum and returns the carry out (1 if the sum does not fit in
// 64 bits). The x86-64 intrinsic _addcarry_u64() does the same.
static inline unsigned char sp_add_carry_u64(unsigned char carry_in, uint64_t a, uint64_t b, uint64_t *sum) {
  const uint64_t partial = a + b;
  *sum = partial + carry_in;
  return (unsigned char)((partial < a) | (*sum < partial));
}

// wasm2c's generated C checks every memory access with checked_add_u64(), and when the compiler is MSVC that
// function calls _addcarry_u64(). MSVC has that intrinsic only for x86-64. For arm64 it compiles the call as a call
// to an undeclared function, and the link fails (LNK2001: unresolved external symbol _addcarry_u64). On MSVC for
// any other processor, make the call go to sp_add_carry_u64() instead.
#if defined(_MSC_VER) && !defined(_M_X64)
#define _addcarry_u64 sp_add_carry_u64
#endif

#include "wasm-rt.h"

// wasm2c counts nested calls as each one begins and ends (FUNC_PROLOGUE, FUNC_EPILOGUE). An exception, which every
// error, throw and longjmp of mruby's is, leaves calls without ending them, and wasm2c doesn't take them off the count.
// So each one caught would leave the count higher for as long as the thread lives, and in the end the module would trap
// with only a few calls nested. Here the target of a try also holds the count, and it is put back when an exception
// lands there. wasm2c's sources use the type and the macro by these names.
//
// The type is theirs (wasm-rt.h), and then depth. In a plugin, wasm2c's runtime is the copy that Clockwork compiles for
// the engine's module, which has their type, so everything before depth must be where they have it.
#if !WASM_RT_STACK_DEPTH_COUNT
#error "sp_module_config.h expects wasm2c to count nested calls"
#endif
typedef struct {
  bool initialized;
  jmp_buf buffer;
  uint32_t depth;
} sp_unwind_target;
typedef char sp_unwind_target_is_theirs[offsetof(sp_unwind_target, buffer) == offsetof(wasm_rt_jmp_buf, buffer) && offsetof(sp_unwind_target, depth) >= offsetof(wasm_rt_jmp_buf, buffer) + sizeof(jmp_buf) ? 1 : -1];
#define wasm_rt_jmp_buf sp_unwind_target
#undef wasm_rt_try
#define wasm_rt_try(target) \
  (((target).depth = wasm_rt_call_stack_depth, WASM_RT_SETJMP_EXN(target)) ? (wasm_rt_call_stack_depth = (target).depth, 1) : 0)

#endif
