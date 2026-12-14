#ifndef HABU_PORTABLE_H
#define HABU_PORTABLE_H
#include "runner.h"
#include "dispatch.h"
#include <stdbool.h>
#include <stdint.h>

typedef struct habu_portable habu_portable;

/* Use on a single engine thread. Start once before open; close all modules
   before stop. The interpreter emits no executable memory. */
bool habu_portable_start(void);
void habu_portable_stop(void);

/* Copies the checked compiler's bytecode. A module keeps its mutable memory
   between calls. fail receives an optional transient UTF-8 error string. */
habu_portable *habu_portable_open(const uint8_t *bytes, uint32_t size, char *fail, uint32_t fail_size);
void habu_portable_close(habu_portable *module);

/* As in the Habu module ABI: 0 success, 1 Habu throw, -1 host or Wasm failure.
   A trap doesn't roll back state; after a trap this instance must be closed. */
int habu_portable_run(habu_portable *module, habu_output output, habu_output diagnostic, void *context);
/* Try the instance owner's admitted dynamic bodies, then its original
   callable table. Callbacks never install a word or change ownership. */
int habu_portable_dispatch(habu_portable *module, uint32_t slot, uint32_t ctx,
                           bool (*admitted)(void *, uint32_t, habu_body *), void *owner);
void habu_portable_set_owner(habu_portable *module,
                             bool (*admitted)(void *, uint32_t, habu_body *), void *owner);
uint8_t *habu_portable_memory(habu_portable *module, size_t *length);

#endif
