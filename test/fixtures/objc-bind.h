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
