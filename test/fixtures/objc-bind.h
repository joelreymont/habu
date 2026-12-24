typedef signed long NSInteger;
typedef double CGFloat;
typedef _Bool BOOL;
typedef struct { CGFloat x, y; } CGPoint;
__attribute__((objc_root_class))
@interface NSObject
+ (id)alloc;
- (id)init;
@end
@interface Demo : NSObject
- (NSInteger)add:(NSInteger)value;
- (CGFloat)scale:(CGFloat)value;
- (BOOL)ready;
- (id)child;
- (void)setChild:(Demo *)child;
- (CGPoint)point;
- (void)doLater:(void (^)(BOOL))body;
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
