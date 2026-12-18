#!/usr/bin/env bash
set -euo pipefail
shopt -s nullglob

if [[ "${GITHUB_REF_NAME:-}" == v* ]]; then
  VERSION="${GITHUB_REF_NAME#v}"
else
  VERSION="$(awk '/^version:/{print $2; exit}' monadadvance.cabal)"
  VERSION="${VERSION:-3.0.0.1}"
fi
APP="MonadAdvance.app"
APP_EXEC="MonadAdvance"
ARCHIVE="MonadAdvance-${VERSION}-macos-$(uname -m).zip"

echo "==> Cleaning previous build artifacts"
rm -rf -- "${APP:?}" "${ARCHIVE:?}"

mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Frameworks" "$APP/Contents/Resources"

echo "==> Building macOS .icns icon"
mkdir -p icon.iconset
for sz in 16 32 64 128 256 512; do
  sips -z $sz $sz assets/icon_1024.png --out "icon.iconset/icon_${sz}x${sz}.png" >/dev/null
  dbl=$((sz * 2))
  sips -z $dbl $dbl assets/icon_1024.png --out "icon.iconset/icon_${sz}x${sz}@2x.png" >/dev/null
done
iconutil -c icns icon.iconset -o "$APP/Contents/Resources/MonadAdvance.icns"
rm -rf icon.iconset

for llvm_bin in /opt/local/libexec/llvm-20/bin /opt/local/libexec/llvm-20/bin /opt/local/libexec/llvm-19/bin; do
  if [ -x "$llvm_bin/opt" ]; then
    export PATH="$llvm_bin:$PATH"
    break
  fi
done
if ! command -v opt >/dev/null 2>&1 && command -v brew >/dev/null 2>&1; then
  for llvm_formula in llvm@20 llvm@20 llvm@19 llvm; do
    LLVM_PREFIX="$(brew --prefix "$llvm_formula" 2>/dev/null || true)"
    if [ -n "$LLVM_PREFIX" ] && [ -x "$LLVM_PREFIX/bin/opt" ]; then
      export PATH="$LLVM_PREFIX/bin:$PATH"
      break
    fi
  done
fi

command -v opt >/dev/null 2>&1 || { echo "Error: LLVM opt not found (install MacPorts llvm-20 or Homebrew llvm@20)"; exit 1; }
echo "==> Building Haskell binary (LLVM: $(opt --version | head -n 1))"
cabal build -O2 exe:monadadvance 2>&1 | sed 's/^/    /'
cp -v "$(cabal list-bin exe:monadadvance)" "$APP/Contents/MacOS/$APP_EXEC" | sed 's/^/    /'
chmod -v +w "$APP/Contents/MacOS/$APP_EXEC" | sed 's/^/    /'

echo "==> Bundling SDL2 & SDL3 into Contents/Frameworks"
dylibbundler -od -b \
  -x "$APP/Contents/MacOS/$APP_EXEC" \
  -d "$APP/Contents/Frameworks/" \
  -p @executable_path/../Frameworks/ 2>&1 | sed 's/^/    /'

SDL3_LIB="$(brew --prefix sdl3)/lib/libSDL3.0.dylib"
if [ -f "$SDL3_LIB" ]; then
  cp -L "$SDL3_LIB" "$APP/Contents/Frameworks/libSDL3.dylib"
  chmod 755 "$APP/Contents/Frameworks/libSDL3.dylib"
  install_name_tool -id @loader_path/libSDL3.dylib "$APP/Contents/Frameworks/libSDL3.dylib"
  if [ -f "$APP/Contents/Frameworks/libSDL3.0.dylib" ]; then
    install_name_tool -change @executable_path/../Frameworks/libSDL3.0.dylib @executable_path/../Frameworks/libSDL3.dylib "$APP/Contents/MacOS/$APP_EXEC" 2>/dev/null || true
    rm -f "$APP/Contents/Frameworks/libSDL3.0.dylib"
  fi
fi
install_name_tool -add_rpath @executable_path/../Frameworks "$APP/Contents/MacOS/$APP_EXEC" 2>/dev/null || true

echo "==> Verifying linked libraries & detecting minimum macOS version"
otool -L "$APP/Contents/MacOS/$APP_EXEC" | sed 's/^/    /'
otool -L "$APP/Contents/MacOS/$APP_EXEC" | grep -q "/opt/local" && { echo "    Error: /opt/local path leaked"; exit 1; }

MIN_MACOS=$(
  for bin in "$APP/Contents/MacOS/$APP_EXEC" "$APP/Contents/Frameworks/"*.dylib; do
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
  <key>CFBundleIconFile</key>
  <string>MonadAdvance</string>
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
for target in "$APP/Contents/Frameworks/"*.dylib "$APP/Contents/MacOS/$APP_EXEC" "$APP"; do
  codesign --verbose --force --sign - "$target" 2>&1 | sed 's/^/    /'
done
codesign --verify --deep --strict --verbose "$APP" 2>&1 | sed 's/^/    /'

echo "==> Packaging $ARCHIVE"
ditto -c -k --sequesterRsrc --keepParent "$APP" "$ARCHIVE"

echo "==> Done! Created $ARCHIVE ($(du -sh "$ARCHIVE" | cut -f1)) [macOS ${MIN_MACOS}+]"
