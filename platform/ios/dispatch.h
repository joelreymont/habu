#ifndef HABU_DISPATCH_H
#define HABU_DISPATCH_H
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* An immutable callable body after checked publication. The publisher owns
   the byte slices and relocations for the lifetime of the session. */
typedef struct {
    const uint8_t *bytes;
    size_t length;
} habu_body;

typedef struct {
    void *host;
    bool guest_dispatch_import;  /* function index 0 is dispatch(ctx, slot) */
    /* Each borrow is consumed before another call can grow Wasm memory. */
    uint8_t *(*memory)(void *host, size_t *length);
    bool (*portable_body)(void *host, uint32_t slot, habu_body *result);
    /* Call a linked primitive or other static guest function in this instance. */
    int (*static_call)(void *host, bool indirect, uint32_t slot, uint32_t ctx);
} habu_dispatch;

/* Run a portable body or an original static table slot. ABI: status 0/1;
   -1 means that dispatch trapped. The shared Habu context is never copied. */
int habu_dispatch_call(habu_dispatch *dispatch, uint32_t slot, uint32_t ctx);
#endif
