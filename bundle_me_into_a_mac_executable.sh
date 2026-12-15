#!/usr/bin/env bash
set -euo pipefail
shopt -s nullglob

if [[ "${GITHUB_REF_NAME:-}" == v* ]]; then
  VERSION="${GITHUB_REF_NAME#v}"
else
  VERSION="1.1.0.2"
fi
APP="MonadAdvance.app"
APP_EXEC="MonadAdvance"
ARCHIVE="MonadAdvance-${VERSION}-macos-$(uname -m).zip"

echo "==> Cleaning previous build artifacts"
rm -rf -- "${APP:?}" "${ARCHIVE:?}"

echo "==> Compiling native Cocoa launcher stub"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Frameworks"
clang -fobjc-arc -framework Cocoa -x objective-c - -o "$APP/Contents/MacOS/$APP_EXEC" <<'OBJC'
#import <Cocoa/Cocoa.h>
#include <unistd.h>
#include <libgen.h>

static void launch_rom(NSString *romPath) {
    NSString *binPath = [[[NSBundle mainBundle] bundlePath] stringByAppendingPathComponent:@"Contents/MacOS/monadadvance-bin"];
    char *dir = strdup([romPath fileSystemRepresentation]);
    chdir(dirname(dir));
    free(dir);
    const char *bin = [binPath fileSystemRepresentation];
    const char *rom = [romPath fileSystemRepresentation];
    char *const argv[] = { (char *)bin, (char *)rom, NULL };
    execv(bin, argv);
}

@interface AppDelegate : NSObject <NSApplicationDelegate>
@property (assign) BOOL openedFile;
@end

@implementation AppDelegate
- (void)application:(NSApplication *)sender openFiles:(NSArray<NSString *> *)filenames {
    self.openedFile = YES;
    if (filenames.count > 0) {
        launch_rom(filenames[0]);
    }
}
- (void)applicationDidFinishLaunching:(NSNotification *)notification {
    dispatch_after(dispatch_time(DISPATCH_TIME_NOW, (int64_t)(0.1 * NSEC_PER_SEC)), dispatch_get_main_queue(), ^{
        if (!self.openedFile) {
            NSOpenPanel *panel = [NSOpenPanel openPanel];
            panel.message = @"Select a Game Boy Advance ROM (.gba):";
            panel.canChooseFiles = YES;
            panel.canChooseDirectories = NO;
            if ([panel runModal] == NSModalResponseOK && panel.URLs.count > 0) {
                launch_rom(panel.URLs[0].path);
            } else {
                [NSApp terminate:nil];
            }
        }
    });
}
@end

int main(int argc, const char *argv[]) {
    if (argc > 1 && strncmp(argv[1], "-psn_", 5) != 0) {
        launch_rom([NSString stringWithUTF8String:argv[1]]);
    }
    @autoreleasepool {
        NSApplication *app = [NSApplication sharedApplication];
        [app setActivationPolicy:NSApplicationActivationPolicyRegular];
        AppDelegate *delegate = [[AppDelegate alloc] init];
        app.delegate = delegate;
        [app activateIgnoringOtherApps:YES];
        [app run];
    }
    return 0;
}
OBJC

echo "==> Building Haskell binary"
cabal build -O2 exe:monadadvance 2>&1 | sed 's/^/    /'
cp -v "$(cabal list-bin exe:monadadvance)" "$APP/Contents/MacOS/monadadvance-bin" | sed 's/^/    /'
chmod -v +w "$APP/Contents/MacOS/monadadvance-bin" | sed 's/^/    /'

echo "==> Bundling SDL2 into Contents/Frameworks"
dylibbundler -od -b \
  -x "$APP/Contents/MacOS/monadadvance-bin" \
  -d "$APP/Contents/Frameworks/" \
  -p @executable_path/../Frameworks/ 2>&1 | sed 's/^/    /'

SDL3_LIB="$(brew --prefix sdl3)/lib/libSDL3.0.dylib"
if [ -f "$SDL3_LIB" ]; then
  cp -L "$SDL3_LIB" "$APP/Contents/Frameworks/libSDL3.dylib"
  chmod 755 "$APP/Contents/Frameworks/libSDL3.dylib"
  install_name_tool -id @loader_path/libSDL3.dylib "$APP/Contents/Frameworks/libSDL3.dylib"
  rm -f "$APP/Contents/Frameworks/libSDL3.0.dylib"
fi

echo "==> Verifying linked libraries & detecting minimum macOS version"
otool -L "$APP/Contents/MacOS/monadadvance-bin" | sed 's/^/    /'
otool -L "$APP/Contents/MacOS/monadadvance-bin" | grep -q "/opt/local" && { echo "    Error: /opt/local path leaked"; exit 1; }

MIN_MACOS=$(
  for bin in "$APP/Contents/MacOS/$APP_EXEC" "$APP/Contents/MacOS/monadadvance-bin" "$APP/Contents/Frameworks/"*.dylib; do
    otool -l "$bin" | awk '/LC_BUILD_VERSION/{f=1} f && /minos/{print $2; f=0}'
  done | sort -t. -k1,1n -k2,2n -k3,3n | tail -n 1
)
MIN_MACOS="${MIN_MACOS:-11.0}"
echo "    Detected minimum macOS version: $MIN_MACOS"

echo "==> Writing Info.plist"
cat <<EOF > "$APP/Contents/Info.plist"
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleExecutable</key>
  <string>${APP_EXEC}</string>
  <key>CFBundleIdentifier</key>
  <string>io.github.duckling747.monadadvance</string>
  <key>CFBundleName</key>
  <string>MonadAdvance</string>
  <key>CFBundlePackageType</key>
  <string>APPL</string>
  <key>CFBundleShortVersionString</key>
  <string>${VERSION}</string>
  <key>CFBundleVersion</key>
  <string>${VERSION}</string>
  <key>LSMinimumSystemVersion</key>
  <string>${MIN_MACOS}</string>
  <key>NSHighResolutionCapable</key>
  <true/>
  <key>CFBundleDocumentTypes</key>
  <array>
    <dict>
      <key>CFBundleTypeExtensions</key>
      <array>
        <string>gba</string>
      </array>
      <key>CFBundleTypeName</key>
      <string>Game Boy Advance ROM</string>
      <key>CFBundleTypeRole</key>
      <string>Viewer</string>
    </dict>
  </array>
</dict>
</plist>
EOF

echo "==> Code signing $APP (inside-out)"
chmod -v +w "$APP/Contents/Frameworks/"*.dylib | sed 's/^/    /'
for target in "$APP/Contents/Frameworks/"*.dylib "$APP/Contents/MacOS/monadadvance-bin" "$APP/Contents/MacOS/$APP_EXEC" "$APP"; do
  codesign --verbose --force --sign - "$target" 2>&1 | sed 's/^/    /'
done
codesign --verify --deep --strict --verbose "$APP" 2>&1 | sed 's/^/    /'

echo "==> Packaging $ARCHIVE"
ditto -c -k --sequesterRsrc --keepParent "$APP" "$ARCHIVE"

echo "==> Done! Created $ARCHIVE ($(du -sh "$ARCHIVE" | cut -f1)) [macOS ${MIN_MACOS}+]"
