// A capture-free block with the same ABI as NSArray enumeration.
typedef struct objc_object *Object;
typedef unsigned long Index;
typedef _Bool Stop;
extern void record(Object object, Index index, Stop *stop);
void (^enumerator)(Object, Index, Stop *) = ^(Object object, Index index, Stop *stop) {
    record(object, index, stop);
};

// Clang's scalar capture reference: a 40-byte stack block copied by the caller.
extern void record_capture(Index token, Object object, Index index, Stop *stop);
typedef void (^Enumerator)(Object, Index, Stop *);
extern Enumerator copy_enumerator(Enumerator block);
Enumerator capture(Index token) {
    return copy_enumerator(^(Object object, Index index, Stop *stop) {
        record_capture(token, object, index, stop);
    });
}
