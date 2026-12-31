// Shows what iOS will do with a Home Screen icon in the Dark look.
//
// macOS has the same converter, in a private framework. It separates the art
// from the background, and iOS puts the art on black. If it can't separate
// them, the icon stays light.
//
//   clang -fobjc-arc -framework Foundation -framework CoreGraphics \
//     -framework ImageIO -o /tmp/check-dark-icon check-dark-icon.m
//   /tmp/check-dark-icon OUTPUT_DIR ICON.png...
//
// Prints "separated" or "stays light" for each icon and writes the separated
// art to OUTPUT_DIR, which must exist.

#import <CoreGraphics/CoreGraphics.h>
#import <Foundation/Foundation.h>
#import <ImageIO/ImageIO.h>
#import <dlfcn.h>
#import <objc/message.h>

typedef id (*Init)(id, SEL, unsigned long);
typedef CGImageRef (*Separate)(id, SEL, CGImageRef, __autoreleasing id *);

int main(int argc, char **argv) {
  @autoreleasepool {
    if (argc < 3) {
      fprintf(stderr, "usage: check-dark-icon OUTPUT_DIR ICON.png...\n");
      return 2;
    }
    dlopen("/System/Library/PrivateFrameworks/IconServices.framework/"
           "IconServices",
           RTLD_NOW);
    Class converter = NSClassFromString(@"ISIconSegmentation");
    SEL separate = sel_registerName("createForegroundImageWithCGImage:feedback:");
    if (![converter instancesRespondToSelector:separate]) {
      fprintf(stderr, "This version of macOS has no matching converter.\n");
      return 2;
    }

    int light = 0;
    for (int i = 2; i < argc; i++) {
      NSURL *path = [NSURL fileURLWithPath:@(argv[i])];
      CGImageSourceRef source =
          CGImageSourceCreateWithURL((__bridge CFURLRef)path, NULL);
      CGImageRef icon =
          source ? CGImageSourceCreateImageAtIndex(source, 0, NULL) : NULL;
      if (!icon) {
        fprintf(stderr, "Can't read %s\n", argv[i]);
        return 2;
      }

      id segmentation = ((Init)objc_msgSend)(
          [converter alloc], sel_registerName("initWithIdiom:"), 0);
      __autoreleasing id feedback = nil;
      CGImageRef art =
          ((Separate)objc_msgSend)(segmentation, separate, icon, &feedback);
      printf("%s: %s\n", argv[i], art ? "separated" : "stays light");
      if (!art) {
        light++;
        continue;
      }

      NSURL *output = [[NSURL fileURLWithPath:@(argv[1])]
          URLByAppendingPathComponent:path.lastPathComponent];
      CGImageDestinationRef file = CGImageDestinationCreateWithURL(
          (__bridge CFURLRef)output, CFSTR("public.png"), 1, NULL);
      if (!file) {
        fprintf(stderr, "Can't write to %s\n", argv[1]);
        return 2;
      }
      CGImageDestinationAddImage(file, art, NULL);
      CGImageDestinationFinalize(file);
    }
    return light > 0;
  }
}
