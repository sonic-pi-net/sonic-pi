// SPDX-License-Identifier: AGPL-3.0-or-later
// Starts the thread a runtime runs on, with a stack of SP_THREAD_STACK_BYTES. In the host module, calls nest up to
// SP_MODULE_CALL_DEPTH deep (sp_module_config.h) before wasm2c's runtime traps, and a call in wasm2c's C uses more
// native stack than the same call in mruby compiled directly. The stack must hold that depth: if it overflowed
// first, the process would crash instead of the module trapping. A thread's default stack is 512 KB on macOS and
// 1 MB on Windows, which is too small. The size is a reservation of address space: pages the thread never touches
// use no memory.
#ifndef SP_THREAD_H
#define SP_THREAD_H

#ifdef __cplusplus
extern "C" {
#endif

#define SP_THREAD_STACK_BYTES (128u * 1024u * 1024u)

typedef struct sp_thread sp_thread;

// Runs body(arg) on a new thread with SP_THREAD_STACK_BYTES of stack. Returns NULL if the thread did not start.
sp_thread *sp_thread_start(void (*body)(void *), void *arg);
// Waits for body to return, then frees `t`. Does nothing if `t` is NULL.
void sp_thread_join(sp_thread *t);

#ifdef __cplusplus
}
#endif
#endif
