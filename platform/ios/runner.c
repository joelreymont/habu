#include "runner.h"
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
