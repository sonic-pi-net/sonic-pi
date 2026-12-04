// SPDX-License-Identifier: AGPL-3.0-or-later
// Implements sp_thread.h with _beginthreadex on Windows and pthreads elsewhere.
#include "sp_thread.h"

#include <stdlib.h>

#ifdef _WIN32
#include <windows.h>
#include <process.h>

struct sp_thread {
  HANDLE handle;
  void (*body)(void *);
  void *arg;
};

static unsigned __stdcall run(void *p) {
  sp_thread *t = p;
  t->body(t->arg);
  return 0;
}

sp_thread *sp_thread_start(void (*body)(void *), void *arg) {
  sp_thread *t = calloc(1, sizeof *t);
  if (!t) return NULL;
  t->body = body;
  t->arg = arg;
  // STACK_SIZE_PARAM_IS_A_RESERVATION makes the size the stack's reservation, not its initial commit.
  t->handle = (HANDLE)_beginthreadex(NULL, SP_THREAD_STACK_BYTES, run, t, STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
  if (!t->handle) { free(t); return NULL; }
  return t;
}

void sp_thread_join(sp_thread *t) {
  if (!t) return;
  WaitForSingleObject(t->handle, INFINITE);
  CloseHandle(t->handle);
  free(t);
}

#else
#include <pthread.h>

struct sp_thread {
  pthread_t thread;
  void (*body)(void *);
  void *arg;
};

static void *run(void *p) {
  sp_thread *t = p;
  t->body(t->arg);
  return NULL;
}

sp_thread *sp_thread_start(void (*body)(void *), void *arg) {
  sp_thread *t = calloc(1, sizeof *t);
  if (!t) return NULL;
  t->body = body;
  t->arg = arg;
  pthread_attr_t attr;
  int failed = pthread_attr_init(&attr);
  if (!failed) {
    failed = pthread_attr_setstacksize(&attr, SP_THREAD_STACK_BYTES) || pthread_create(&t->thread, &attr, run, t);
    pthread_attr_destroy(&attr);
  }
  if (failed) { free(t); return NULL; }
  return t;
}

void sp_thread_join(sp_thread *t) {
  if (!t) return;
  pthread_join(t->thread, NULL);
  free(t);
}
#endif
