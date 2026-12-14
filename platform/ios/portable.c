#ifdef HABU_PORTABLE_WAMR
#include "portable.h"
#include "wasm_export.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct habu_portable {
    uint8_t *bytes;
    wasm_module_t file;
    wasm_module_inst_t instance;
    wasm_exec_env_t exec;
    wasm_function_inst_t run, out_base, out_len, err_base, err_len;
    bool trapped;
    bool (*admitted)(void *, uint32_t, habu_body *);
    void *owner;
};

static int32_t engine_dispatch(wasm_exec_env_t env, int32_t ctx, int32_t slot);
static NativeSymbol engine_natives[] = {
    {"dispatch", engine_dispatch, "(ii)i", NULL},
};

bool habu_portable_start(void) {
    if (!wasm_runtime_init()) return false;
    if (wasm_runtime_register_natives("habu.engine", engine_natives, 1)) return true;
    wasm_runtime_destroy();
    return false;
}
void habu_portable_stop(void) { wasm_runtime_destroy(); }

void habu_portable_close(habu_portable *m) {
    if (!m) return;
    if (m->exec) wasm_runtime_destroy_exec_env(m->exec);
    if (m->instance) wasm_runtime_deinstantiate(m->instance);
    if (m->file) wasm_runtime_unload(m->file);
    free(m->bytes);
    free(m);
}

static wasm_function_inst_t lookup_i32(habu_portable *m, const char *name) {
    wasm_function_inst_t fn = wasm_runtime_lookup_function(m->instance, name);
    if (!fn || wasm_func_get_param_count(fn, m->instance) ||
        wasm_func_get_result_count(fn, m->instance) != 1) return NULL;
    wasm_valkind_t type;
    wasm_func_get_result_types(fn, m->instance, &type);
    return type == WASM_I32 ? fn : NULL;
}

habu_portable *habu_portable_open(const uint8_t *bytes, uint32_t size, char *fail, uint32_t fail_size) {
    static const uint8_t magic_version[] = {0, 'a', 's', 'm', 1, 0, 0, 0};
    char message[256] = "not a core WebAssembly module";
    habu_portable *m = NULL;
    if (!bytes || size < sizeof magic_version || memcmp(bytes, magic_version, sizeof magic_version)) goto error;
    m = calloc(1, sizeof *m);
    if (!m || !(m->bytes = malloc(size))) {
        snprintf(message, sizeof message, "out of memory loading Habu module");
        goto error;
    }
    memcpy(m->bytes, bytes, size);
    m->file = wasm_runtime_load(m->bytes, size, message, sizeof message);
    if (!m->file) goto error;
    const uint32_t vm_stack = 128 * 1024;
    m->instance = wasm_runtime_instantiate(m->file, vm_stack, 0, message, sizeof message);
    if (!m->instance) goto error;
    m->run = lookup_i32(m, "run");
    m->out_base = lookup_i32(m, "out-base");
    m->out_len = lookup_i32(m, "out-len");
    m->err_base = lookup_i32(m, "err-base");
    m->err_len = lookup_i32(m, "err-len");
    if (!m->run || !m->out_base || !m->out_len || !m->err_base || !m->err_len) {
        snprintf(message, sizeof message, "module is missing the Habu run/output ABI");
        goto error;
    }
    m->exec = wasm_runtime_create_exec_env(m->instance, vm_stack);
    if (!m->exec) {
        snprintf(message, sizeof message, "could not allocate the interpreter stack");
        goto error;
    }
    wasm_runtime_set_custom_data(m->instance, m);
    return m;

error:
    if (fail && fail_size) snprintf(fail, fail_size, "%s", message);
    habu_portable_close(m);
    return NULL;
}

static bool copy_output(habu_portable *m, wasm_function_inst_t base, wasm_function_inst_t len,
                        habu_output output, void *context) {
    uint32_t address = 0, count = 0;
    if (!wasm_runtime_call_wasm(m->exec, base, 0, &address) ||
        !wasm_runtime_call_wasm(m->exec, len, 0, &count)) return false;
    if (!count) return true;
    if (!wasm_runtime_validate_app_addr(m->instance, address, count)) return false;
    const uint8_t *data = wasm_runtime_addr_app_to_native(m->instance, address);
    if (!data) return false;
    if (output) output(context, data, count);
    return true;
}

int habu_portable_run(habu_portable *m, habu_output output, habu_output diagnostic, void *context) {
    uint32_t status = 0;
    if (!m || m->trapped) return -1;
    if (wasm_runtime_call_wasm(m->exec, m->run, 0, &status) && status <= 1 &&
        copy_output(m, m->out_base, m->out_len, output, context) &&
        copy_output(m, m->err_base, m->err_len, diagnostic, context)) return (int)status;
    m->trapped = true;
    const char *error = wasm_runtime_get_exception(m->instance);
    if (diagnostic && error) diagnostic(context, (const uint8_t *)error, strlen(error));
    return -1;
}

uint8_t *habu_portable_memory(habu_portable *m, size_t *length) {
    *length = 0;
    if (!m || m->trapped) return NULL;
    wasm_memory_inst_t memory = wasm_runtime_get_default_memory(m->instance);
    if (!memory) return NULL;
    uint64_t count = (uint64_t)wasm_memory_get_bytes_per_page(memory) * wasm_memory_get_cur_page_count(memory);
    if (count > SIZE_MAX) return NULL;
    *length = (size_t)count;
    return wasm_memory_get_base_address(memory);
}

struct binding {
    habu_portable *module;
    bool (*admitted)(void *, uint32_t, habu_body *);
    void *owner;
};

static uint8_t *borrow(void *binding, size_t *bytes) {
    return habu_portable_memory(((struct binding *)binding)->module, bytes);
}

static bool lookup(void *binding, uint32_t slot, habu_body *body) {
    struct binding *b = binding;
    return b->admitted && b->admitted(b->owner, slot, body);
}

static int call_static(void *binding, bool indirect, uint32_t index, uint32_t ctx) {
    struct binding *b = binding;
    /* The published body must relocate engine calls to callable table slots.
       Raw internal function indices have no meaning across publication. */
    if (!indirect || !wasm_runtime_call_indirect(b->module->exec, index, 1, &ctx)) return -1;
    return ctx <= 1 ? (int)ctx : -1;
}

int habu_portable_dispatch(habu_portable *module, uint32_t slot, uint32_t ctx,
                           bool (*admitted)(void *, uint32_t, habu_body *), void *owner) {
    if (!module || module->trapped || !admitted) return -1;
    struct binding b = {module, admitted, owner};
    habu_dispatch dispatch = {&b, false, borrow, lookup, call_static};
    int status = habu_dispatch_call(&dispatch, slot, ctx);
    if (status < 0) module->trapped = true;
    return status;
}

void habu_portable_set_owner(habu_portable *module,
                             bool (*admitted)(void *, uint32_t, habu_body *), void *owner) {
    if (!module || module->trapped) return;
    module->admitted = admitted;
    module->owner = owner;
}

static int32_t engine_dispatch(wasm_exec_env_t env, int32_t ctx, int32_t slot) {
    wasm_module_inst_t instance = wasm_runtime_get_module_inst(env);
    habu_portable *module = wasm_runtime_get_custom_data(instance);
    if (!module || module->trapped) return -1;
    struct binding b = {module, module->admitted, module->owner};
    habu_dispatch dispatch = {&b, true, borrow, lookup, call_static};
    int status = habu_dispatch_call(&dispatch, (uint32_t)slot, (uint32_t)ctx);
    if (status < 0) {
        module->trapped = true;
        wasm_runtime_set_exception(instance, "portable callable trapped");
    }
    return status;
}
#endif
