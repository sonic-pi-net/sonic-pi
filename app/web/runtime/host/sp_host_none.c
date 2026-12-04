// SPDX-License-Identifier: AGPL-3.0-or-later
// The sp_host_* file-access functions (sp_host.h) for a host that has no files. sp_host_has_files() returns 0, so
// the runtime behaves as it does on the web. For a program that links the host module and does not implement the
// functions itself (sp-trace).
#include "sp_host.h"

int sp_host_has_files(void *host) { (void)host; return 0; }
int sp_host_describe_sample(void *host, const char *path, int64_t facts[3]) { (void)host; (void)path; (void)facts; return 0; }
int32_t sp_host_list_sound_files(void *host, const char *dir, int recursive) { (void)host; (void)dir; (void)recursive; return -1; }
int32_t sp_host_list_synthdefs(void *host, const char *dir) { (void)host; (void)dir; return -1; }
int32_t sp_host_read_file(void *host, const char *path) { (void)host; (void)path; return -1; }
int32_t sp_host_expand_path(void *host, const char *path) { (void)host; (void)path; return -1; }
int32_t sp_host_sample_onsets(void *host, const char *path) { (void)host; (void)path; return -1; }
void sp_host_take(void *host, void *into, int32_t size) { (void)host; (void)into; (void)size; }
