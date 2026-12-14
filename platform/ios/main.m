#import <UIKit/UIKit.h>
#include "runner.h"

static void AppendOutput(void *context, const unsigned char *bytes, size_t length) {
    NSMutableData *data = (__bridge NSMutableData *)context;
    [data appendBytes:bytes length:length];
}

@interface HabuScene : UIResponder <UIWindowSceneDelegate>
@property(nonatomic, strong) UIWindow *window;
@end

@implementation HabuScene
- (void)scene:(UIScene *)scene willConnectToSession:(UISceneSession *)session
      options:(UISceneConnectionOptions *)options {
    if (![scene isKindOfClass:UIWindowScene.class]) return;
    UIViewController *controller = [UIViewController new];
    controller.title = @"Habu";
    controller.view.backgroundColor = UIColor.systemBackgroundColor;
    UITextView *text = [UITextView new];
    text.translatesAutoresizingMaskIntoConstraints = NO;
    text.font = [UIFont preferredFontForTextStyle:UIFontTextStyleBody];
    text.adjustsFontForContentSizeCategory = YES;
    text.editable = NO;
    [controller.view addSubview:text];
    UILayoutGuide *safe = controller.view.safeAreaLayoutGuide;
    [NSLayoutConstraint activateConstraints:@[
        [text.topAnchor constraintEqualToAnchor:safe.topAnchor constant:12],
        [text.bottomAnchor constraintEqualToAnchor:safe.bottomAnchor constant:-12],
        [text.leadingAnchor constraintEqualToAnchor:safe.leadingAnchor constant:12],
        [text.trailingAnchor constraintEqualToAnchor:safe.trailingAnchor constant:-12],
    ]];
    NSMutableData *data = [NSMutableData data];
    int result = habu_run_bundled(AppendOutput, (__bridge void *)data);
    NSString *output = [[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding] ?: @"";
    text.text = [NSString stringWithFormat:@"%@\n\n%@", result ? @"Bundled program failed" : @"Bundled Habu program ran", output];
    self.window = [[UIWindow alloc] initWithWindowScene:(UIWindowScene *)scene];
    self.window.rootViewController = [[UINavigationController alloc] initWithRootViewController:controller];
    [self.window makeKeyAndVisible];
}
@end

@interface HabuApp : UIResponder <UIApplicationDelegate>
@end

@implementation HabuApp
- (UISceneConfiguration *)application:(UIApplication *)application
 configurationForConnectingSceneSession:(UISceneSession *)session
 options:(UISceneConnectionOptions *)options {
    UISceneConfiguration *configuration = [[UISceneConfiguration alloc] initWithName:nil sessionRole:session.role];
    configuration.delegateClass = HabuScene.class;
    return configuration;
}
@end

int main(int argc, char *argv[]) {
    @autoreleasepool { return UIApplicationMain(argc, argv, nil, NSStringFromClass(HabuApp.class)); }
}
