// A capture-free block with the same ABI as NSArray enumeration.
typedef struct objc_object *Object;
typedef unsigned long Index;
typedef _Bool Stop;
extern void record(Object object, Index index, Stop *stop);
void (^enumerator)(Object, Index, Stop *) = ^(Object object, Index index, Stop *stop) {
    record(object, index, stop);
};
