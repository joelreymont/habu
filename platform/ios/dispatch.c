#include "dispatch.h"
#include <stdlib.h>

typedef struct { const uint8_t *next, *end; } cursor;
typedef struct { uint64_t *cells; size_t count, cap; } stack;

static bool read_byte(cursor *c, uint8_t *out) {
    if (c->next == c->end) return false;
    *out = *c->next++;
    return true;
}

static bool leb(cursor *c, unsigned width, bool sign, uint64_t *out) {
    uint64_t result = 0;
    for (unsigned at = 0; at < width; at += 7) {
        uint8_t b;
        if (!read_byte(c, &b)) return false;
        unsigned available = width - at;
        uint8_t payload = b & 127;
        if (available < 7) {
            uint8_t mask = (uint8_t)(127u << available) & 127;
            bool negative = sign && (payload & (1u << (available - 1)));
            if ((payload & mask) != (negative ? mask : 0) || (b & 128)) return false;
        }
        result |= (uint64_t)payload << at;
        if (!(b & 128)) {
            if (sign && (b & 64) && at + 7 < 64) result |= UINT64_MAX << (at + 7);
            *out = width == 32 ? (uint32_t)result : result;
            return true;
        }
    }
    return false;
}

static bool push(stack *s, uint64_t value) {
    if (s->count == s->cap) {
        if (s->cap > SIZE_MAX / sizeof(uint64_t) / 2) return false;
        size_t capacity = s->cap ? s->cap * 2 : 16;
        void *buffer = realloc(s->cells, capacity * sizeof(uint64_t));
        if (!buffer) return false;
        s->cells = buffer;
        s->cap = capacity;
    }
    s->cells[s->count++] = value;
    return true;
}

static bool pop(stack *s, uint64_t *value) {
    if (!s->count) return false;
    *value = s->cells[--s->count];
    return true;
}

static bool compare(uint8_t op, uint64_t a, uint64_t b, uint64_t *result) {
    if (op >= 0x46 && op <= 0x4f) {
        op = (uint8_t)(op - 0x46);
        a = (uint32_t)a;
        b = (uint32_t)b;
        if (op >= 2 && !(op & 1)) { a ^= UINT32_C(0x80000000); b ^= UINT32_C(0x80000000); }
    } else if (op >= 0x51 && op <= 0x5a) {
        op = (uint8_t)(op - 0x51);
        if (op >= 2 && !(op & 1)) { a ^= UINT64_C(0x8000000000000000); b ^= UINT64_C(0x8000000000000000); }
    } else return false;
    if (op == 0) *result = a == b;
    else if (op == 1) *result = a != b;
    else if (op <= 3) *result = a < b;
    else if (op <= 5) *result = a > b;
    else if (op <= 7) *result = a <= b;
    else *result = a >= b;
    return true;
}

static bool memory_op(habu_dispatch *d, cursor *c, stack *s, uint8_t op) {
    uint64_t align, offset, addr, value = 0;
    const bool load = op <= 0x35;
    unsigned width;
    switch (op) {
    case 0x28: case 0x36: width = 4; break;
    case 0x29: case 0x37: width = 8; break;
    case 0x2d: case 0x31: case 0x3a: case 0x3c: width = 1; break;
    default: return false;
    }
    if (!leb(c, 32, false, &align) || !leb(c, 32, false, &offset) ||
        (!load && !pop(s, &value)) || !pop(s, &addr) || addr > UINT32_MAX) return false;
    addr += offset;
    size_t count = 0;
    uint8_t *base = d->memory(d->host, &count);
    if (!base || addr > count || width > count - addr) return false;
    for (unsigned i = 0; i != width; ++i)
        if (load) value |= (uint64_t)base[addr + i] << (8 * i);
        else base[addr + i] = (uint8_t)(value >> (8 * i));
    return !load || push(s, value);
}

/* Skip the immediate of an instruction while searching structured bounds.
   The same supported subset is used by the active interpreter. */
static bool skip(cursor *c, uint8_t op) {
    uint64_t imm;
    uint8_t type;
    switch (op) {
    case 0x02: case 0x03: case 0x04:
        return read_byte(c, &type) && (type == 0x40 || type == 0x7f || type == 0x7e);
    case 0x0c: case 0x0d: case 0x10: case 0x20: case 0x21: case 0x22:
        return leb(c, 32, false, &imm);
    case 0x11: case 0x28: case 0x29: case 0x2d: case 0x31:
    case 0x36: case 0x37: case 0x3a: case 0x3c:
        return leb(c, 32, false, &imm) && leb(c, 32, false, &imm);
    case 0x41: return leb(c, 32, true, &imm);
    case 0x42: return leb(c, 64, true, &imm);
    default: return (op <= 0x01 || op == 0x05 || op == 0x0b || op == 0x0f ||
        op == 0x1a || (op >= 0x45 && op <= 0x5a) ||
        (op >= 0x6a && op <= 0x88) || op == 0xa7 || op == 0xad);
    }
}

typedef struct { const uint8_t *start, *alt, *end; size_t base; uint8_t op, results; } block;
static bool boundaries(cursor body, block *label) {
    size_t nesting = 0;
    label->start = body.next;
    while (body.next < body.end) {
        const uint8_t *at = body.next;
        uint8_t op = *body.next++;
        if (op == 0x0b && !nesting) { label->end = at; return true; }
        if (op == 0x05 && !nesting) label->alt = body.next;
        if (op == 0x02 || op == 0x03 || op == 0x04) ++nesting;
        if (op == 0x0b) --nesting;
        if (!skip(&body, op)) return false;
    }
    return false;
}

static bool close_stack(stack *s, block b) {
    if (s->count < b.base + b.results) return false;
    uint64_t value = b.results ? s->cells[s->count - 1] : 0;
    s->count = b.base;
    return !b.results || push(s, value);
}

static int dispatch_at(habu_dispatch *d, uint32_t slot, uint32_t ctx, unsigned depth);

static int run_body(habu_dispatch *d, habu_body body, uint32_t ctx, unsigned depth) {
    cursor code = {body.bytes, body.bytes + body.length};
    stack values = {0}, locals = {0};
    block *labels = NULL;
    size_t num_labels = 0, label_cap = 0;
    int result = -1;
    uint64_t groups, n, a, b, v;
    uint8_t op, type;
    if (!push(&locals, ctx) || !leb(&code, 32, false, &groups)) goto done;
    for (uint64_t i = 0; i < groups; ++i) {
        if (!leb(&code, 32, false, &n) || !read_byte(&code, &type) ||
            (type != 0x7e && type != 0x7f)) goto done;
        for (uint64_t j = 0; j < n; ++j) if (!push(&locals, 0)) goto done;
    }
    while (read_byte(&code, &op)) {
        if (op == 0x0f || (op == 0x0b && !num_labels)) {
            if (pop(&values, &v) && v <= 1) result = (int)v;
            goto done;
        }
        if (op == 0x01) continue;
        if (op == 0x00) goto done;
        if (op == 0x02 || op == 0x03 || op == 0x04) {
            if (!read_byte(&code, &type) || (type != 0x40 && type != 0x7f && type != 0x7e)) goto done;
            a = 1;
            if (op == 0x04 && !pop(&values, &a)) goto done;
            block label = {.base = values.count, .op = op, .results = (type != 0x40)};
            if (!boundaries(code, &label)) goto done;
            if (op == 0x04 && !a && !label.alt) {
                if (label.results) goto done;
                code.next = label.end + 1;
                continue;
            }
            if (num_labels == label_cap) {
                if (label_cap > SIZE_MAX / sizeof(block) / 2) goto done;
                const size_t capacity = label_cap ? label_cap * 2 : 8;
                void *fresh = realloc(labels, capacity * sizeof(block));
                if (!fresh) goto done;
                labels = fresh;
                label_cap = capacity;
            }
            labels[num_labels++] = label;
            if (op == 0x04 && !a) code.next = label.alt;
            continue;
        }
        if (op == 0x05 || op == 0x0b) {
            if (!num_labels) goto done;
            block label = labels[--num_labels];
            if (!close_stack(&values, label)) goto done;
            code.next = label.end + 1;
            continue;
        }
        if (op == 0x0c || op == 0x0d) {
            if (!leb(&code, 32, false, &n)) goto done;
            if (op == 0x0d) { if (!pop(&values, &a)) goto done; if (!a) continue; }
            if (n >= num_labels) goto done;
            num_labels -= (size_t)n + 1;
            block label = labels[num_labels];
            if (label.op == 0x03) {
                if (values.count < label.base) goto done;
                values.count = label.base;
                ++num_labels;
                code.next = label.start;
            } else {
                if (!close_stack(&values, label)) goto done;
                code.next = label.end + 1;
            }
            continue;
        }
        if (op == 0x10 || op == 0x11) {
            if (!leb(&code, 32, false, &n)) goto done;
            const bool host_dispatch = op == 0x10 && n == 0 && d->guest_dispatch_import;
            if (op == 0x11) {
                if (n != 0 || !leb(&code, 32, false, &b) || b != 0 || !pop(&values, &n)) goto done;
            }
            if (host_dispatch && !pop(&values, &n)) goto done;
            if (!pop(&values, &a) || a > UINT32_MAX || n > UINT32_MAX) goto done;
            int status = (op == 0x11 || host_dispatch) ? dispatch_at(d, (uint32_t)n, (uint32_t)a, depth + 1)
                : d->static_call(d->host, false, (uint32_t)n, (uint32_t)a);
            if (status < 0 || status > 1 || !push(&values, (unsigned)status)) goto done;
            continue;
        }
        if (op == 0x1a) { if (!pop(&values, &a)) goto done; continue; }
        if (op == 0x20 || op == 0x21 || op == 0x22) {
            if (!leb(&code, 32, false, &n) || n >= locals.count) goto done;
            if (op == 0x20) { if (!push(&values, locals.cells[n])) goto done; }
            else {
                if (!pop(&values, &a)) goto done;
                locals.cells[n] = a;
                if (op == 0x22 && !push(&values, a)) goto done;
            }
            continue;
        }
        if (op >= 0x28 && op <= 0x3e) {
            if (!memory_op(d, &code, &values, op)) goto done;
            continue;
        }
        if (op == 0x41 || op == 0x42) {
            if (!leb(&code, op == 0x41 ? 32 : 64, true, &a) || !push(&values, a)) goto done;
            continue;
        }
        if (!pop(&values, &b)) goto done;
        if (op == 0xa7 || op == 0xad) v = (uint32_t)b;
        else if (op == 0x45 || op == 0x50) v = op == 0x45 ? !(uint32_t)b : !b;
        else {
            if (!pop(&values, &a)) goto done;
            if (compare(op, a, b, &v)) {
                if (!push(&values, v)) goto done;
                continue;
            }
            switch (op) {
            case 0x6a: v = (uint32_t)(a + b); break;
            case 0x6b: v = (uint32_t)(a - b); break;
            case 0x6c: v = (uint32_t)(a * b); break;
            case 0x71: case 0x83: v = a & b; break;
            case 0x72: case 0x84: v = a | b; break;
            case 0x73: case 0x85: v = a ^ b; break;
            case 0x7c: v = a + b; break;
            case 0x7d: v = a - b; break;
            case 0x7e: v = a * b; break;
            case 0x86: v = a << (b & 63); break;
            case 0x88: v = a >> (b & 63); break;
            default: goto done;
            }
        }
        if (!push(&values, v)) goto done;
    }

done:
    free(labels);
    free(locals.cells);
    free(values.cells);
    return result;
}

static int dispatch_at(habu_dispatch *dispatch, uint32_t slot, uint32_t ctx, unsigned depth) {
    /* Until this lane uses an explicit frame stack, cap the native recursion
       below the platform stack; never let a guest body overflow C frames. */
    if (!dispatch || !slot || !dispatch->memory || !dispatch->portable_body ||
        !dispatch->static_call || depth >= 256) return -1;
    habu_body body;
    if (!dispatch->portable_body(dispatch->host, slot, &body))
        return dispatch->static_call(dispatch->host, true, slot, ctx);
    if (!body.bytes || !body.length) return -1;
    return run_body(dispatch, body, ctx, depth);
}


int habu_dispatch_call(habu_dispatch *dispatch, uint32_t slot, uint32_t ctx) {
    return dispatch_at(dispatch, slot, ctx, 0);
}
