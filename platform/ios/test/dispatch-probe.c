#include "portable.h"
#include "dispatch-bodies.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

static bool bodies(void *unused, uint32_t slot, habu_body *out) {
    (void)unused;
#define BODY(name) if (slot == name##_slot) { *out = (habu_body){name, sizeof name}; return true; }
    BODY(rise1)
    BODY(rise2)
    BODY(twofold1)
    BODY(twofold_next1)
    BODY(branched1)
#undef BODY
    return false;
}

static uint64_t read_word(const uint8_t *at, unsigned width) {
    uint64_t result = 0;
    for (unsigned c = 0; c < width; ++c) result |= (uint64_t)at[c] << (c * 8);
    return result;
}

static void write_word(uint8_t *at, unsigned width, uint64_t bits) {
    for (unsigned c = 0; c < width; ++c) at[c] = (uint8_t)(bits >> (c * 8));
}

static void dispatch(habu_portable *m, uint32_t slot, uint64_t expected) {
    const uint32_t ctx = 0x10000, stack_base = 0x21000;
    size_t bytes;
    uint8_t *memory = habu_portable_memory(m, &bytes);
    assert(memory && bytes > stack_base + 0x10000);
    uint32_t empty = (uint32_t)read_word(memory + ctx, 4);
    assert(empty >= 8);
    write_word(memory + ctx + 8, 4, empty - 8);
    write_word(memory + stack_base + empty - 8, 8, 8);
    assert(habu_portable_dispatch(m, slot, ctx, bodies, NULL) == 0);
    memory = habu_portable_memory(m, &bytes);
    assert(read_word(memory + ctx + 8, 4) == empty - 8);
    uint64_t value = read_word(memory + stack_base + empty - 8, 8);
    assert(value == expected);
    printf("%llu\n", (unsigned long long)value);
}

static void output(void *unused, const unsigned char *bytes, size_t size) {
    (void)unused;
    fwrite(bytes, 1, size, stdout);
}

int main(int argc, char **argv) {
    assert(argc == 2 || argc == 3);
    FILE *file = fopen(argv[1], "rb");
    assert(file && !fseek(file, 0, SEEK_END));
    long size = ftell(file);
    assert(size > 0 && (unsigned long)size <= UINT32_MAX);
    rewind(file);
    uint8_t *bytes = malloc((size_t)size);
    assert(bytes && fread(bytes, 1, (size_t)size, file) == (size_t)size);
    fclose(file);
    assert(habu_portable_start());
    char error[256];
    habu_portable *module = habu_portable_open(bytes, (uint32_t)size, error, sizeof error);
    free(bytes);
    if (!module) { fprintf(stderr, "%s\n", error); return 1; }
    if (argc == 3) {
        habu_portable_set_owner(module, bodies, NULL);
        assert(habu_portable_run(module, output, output, NULL) == 0);
    } else {
        assert(habu_portable_run(module, NULL, NULL, NULL) == 0);
        dispatch(module, twofold1_slot, 30);
        dispatch(module, twofold_next1_slot, 216);
        dispatch(module, twofold1_slot, 30);
    }
    habu_portable_close(module);
    habu_portable_stop();
}
