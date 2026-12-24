typedef signed long NSInteger;
typedef double CGFloat;
typedef _Bool BOOL;
typedef struct { CGFloat x, y; } CGPoint;
typedef struct CGSize { CGFloat width, height; } CGSize;
typedef struct __attribute__((objc_boxable)) CGRect { CGPoint origin; CGSize size; } CGRect;
typedef struct { float x, y, z; } FloatPoint;
typedef struct { float x; double y; } MixedPoint;
typedef struct __attribute__((packed)) { double x, y; } PackedPoint;
typedef CGPoint *PointPointer;
typedef enum Mode : NSInteger Mode;
enum Mode : NSInteger { ModeOff = 0, ModeOn = 1 };
__attribute__((objc_root_class))
@interface NSObject
+ (id)alloc;
- (id)init;
@end
@interface Demo : NSObject
- (NSInteger)add:(NSInteger)value;
- (CGFloat)scale:(CGFloat)value;
- (BOOL)ready;
- (Mode)mode;
- (void)setMode:(Mode)mode;
- (id)child;
- (void)setChild:(Demo *)child;
- (CGPoint)point;
- (CGRect)frame;
- (void)setFrame:(CGRect)frame;
- (FloatPoint)move:(FloatPoint)point distance:(CGFloat)distance;
- (struct CGSize)size;
- (MixedPoint)mixed;
- (PackedPoint)packed;
- (PointPointer)pointPointer;
- (void)doLater:(void (^)(BOOL))body;
- (void (^)(BOOL))handler;
- (void)functionWithBlock:(void (*)(void (^)(BOOL)))fn;
@end
@interface More : NSObject
+ (BOOL)value;
- (double)value;
- (void)raw:(void *)bytes;
- (void)many:(id)first, ...;
@end

@class Forward;
@interface Demo (Extra)
- (BOOL)enabled;
@end
@protocol Named
- (id)name;
@end
@interface Derived : Demo
- (double)scale:(double)value;
- (id<Named>)named;
- (Demo * _Nullable)optionalChild;
@end
@interface Forward : NSObject
- (BOOL)flag;
@end
@interface Collection<__covariant Element> : NSObject
@end
@interface Derived (Collections)
- (Collection<Demo *> *)children;
- (void)setChildren:(Collection<Demo *> *)children;
@end
@interface Demo (AmbiguousA)
- (BOOL)ambiguous;
@end
@interface Demo (AmbiguousB)
- (double)ambiguous;
@end

extern CGRect DemoFrame(CGPoint point, CGSize size);
extern Mode DemoMode(NSInteger value);
extern NSInteger DemoCount(void);
extern void DemoVariadic(int count, ...);
extern int (*DemoFactory(void))(int);
static inline int DemoInline(int n) { return n; }
