#include "portable.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void output(void *ignored, const uint8_t *bytes, size_t count) {
    (void)ignored;
    fwrite(bytes, 1, count, stdout);
}

int main(int argc, char **argv) {
    assert(argc == 2 || argc == 3);
    bool single = argc == 3 && !strcmp(argv[2], "--once");
    FILE *file = fopen(argv[1], "rb");
    assert(file);
    assert(!fseek(file, 0, SEEK_END));
    long size = ftell(file);
    assert(size > 0 && (unsigned long)size <= UINT32_MAX);
    rewind(file);
    uint8_t *bytes = malloc((size_t)size);
    assert(bytes && fread(bytes, 1, (size_t)size, file) == (size_t)size);
    fclose(file);
    assert(habu_portable_start());
    char failure[256];
    assert(habu_portable_open(bytes, 4, failure, sizeof failure) == NULL);
    assert(strstr(failure, "not a core WebAssembly module"));
    habu_portable *instance = habu_portable_open(bytes, (uint32_t)size, failure, sizeof failure);
    habu_portable *other = single ? NULL : habu_portable_open(bytes, (uint32_t)size, failure, sizeof failure);
    free(bytes);
    if (!instance || (!single && !other)) {
        fprintf(stderr, "%s\n", failure);
        return 1;
    }
    assert(habu_portable_run(instance, output, NULL, NULL) == 0);
    if (!single) {
        assert(habu_portable_run(instance, output, NULL, NULL) == 0);
        assert(habu_portable_run(other, output, NULL, NULL) == 0);
    }
    habu_portable_close(other);
    habu_portable_close(instance);
    habu_portable_stop();
}
