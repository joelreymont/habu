#include "runner.h"
#ifdef HABU_PORTABLE_WAMR
#include "portable.h"
#include "habu-bytecode.h"

int habu_run_bundled(habu_output output, void *context) {
    if (!habu_portable_start()) return -1;
    char error[256];
    habu_portable *module = habu_portable_open(habu_bytecode, habu_bytecode_len, error, sizeof error);
    int result = module ? habu_portable_run(module, output, output, context) : -1;
    habu_portable_close(module);
    habu_portable_stop();
    return result;
}
#else
#include "habu.h"

/* Call serially. The WABT runtime's init/free is process-wide.
   Only known programs compiled into the signed application are callable. */
int habu_run_bundled(habu_output output, void *context) {
    wasm_rt_init();
    w2c_habu program = {0};
    wasm2c_habu_instantiate(&program);
    const u32 status = w2c_habu_run(&program);
    const u32 base = w2c_habu_out0x2Dbase(&program);
    const u32 count = w2c_habu_out0x2Dlen(&program);
    const wasm_rt_memory_t *memory = w2c_habu_memory(&program);
    int result = 0;
    if (base > memory->size || count > memory->size - base) {
        result = -1;
    } else {
        if (count) output(context, memory->data + base, count);
        if (status) result = 1;
    }
    wasm2c_habu_free(&program);
    wasm_rt_free();
    return result;
}
#endif
