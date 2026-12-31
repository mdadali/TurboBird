#!/bin/bash
# make_darwin_bundle.sh
#
# Turns the finished Darwin release binary into a distributable macOS app
# bundle and packs it as a ZIP. Run after every build: lazbuild recreates the
# bundle with a symlink and the handle script overwrites the ZIP with the bare
# binary.
#
# Required for the TurboBird update module:
#   - the executable inside the bundle MUST end with "-v<version>"
#     (updatechecker.pas:133)
#   - the ZIP MUST be named "<BaseName>-v<version>.zip"
#     (ExtractVersionFromName)
# Otherwise the updater reports "Could not determine current version" or
# finds no matching file.
set -e

SRC_DIR="$(cd "$(dirname "$0")" && pwd)"
REL_DIR="$SRC_DIR/../bin/x86_64-darwin64-cocoa-release/TurboBird_x86_64-darwin64-cocoa-release"
ICO="$SRC_DIR/resources/data/images/tb_transparent.ico"

VERSION="$(sed -n "s/^ *VERSION *= *'\([^']*\)'.*/\1/p" "$SRC_DIR/version.inc" | head -1)"
if [ -z "$VERSION" ]; then
  echo "WARNING: cannot read version from version.inc - no macOS bundle created"
  exit 0
fi

EXE="TurboBird_x86_64-darwin64-cocoa-release-v$VERSION"
BIN_SRC="$REL_DIR/$EXE"
BUILD_SHORT="${VERSION%.*}"      # 1.2.1.1292 -> 1.2.1
BUILD_NUM="${VERSION##*.}"       # 1.2.1.1292 -> 1292

if [ ! -f "$BIN_SRC" ]; then
  echo "WARNING: $EXE not found - no macOS bundle created"
  exit 0
fi

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
APP="$WORK/TurboBird.app"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources"

cp "$BIN_SRC" "$APP/Contents/MacOS/$EXE"
chmod 755 "$APP/Contents/MacOS/$EXE"
printf 'APPL????' > "$APP/Contents/PkgInfo"

cat > "$APP/Contents/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple Computer//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleDevelopmentRegion</key>       <string>English</string>
  <key>CFBundleExecutable</key>              <string>$EXE</string>
  <key>CFBundleName</key>                    <string>TurboBird</string>
  <key>CFBundleDisplayName</key>             <string>TurboBird</string>
  <key>CFBundleIdentifier</key>              <string>org.turbobird.TurboBird</string>
  <key>CFBundleInfoDictionaryVersion</key>   <string>6.0</string>
  <key>CFBundlePackageType</key>             <string>APPL</string>
  <key>CFBundleSignature</key>               <string>Turb</string>
  <key>CFBundleShortVersionString</key>      <string>$BUILD_SHORT</string>
  <key>CFBundleVersion</key>                 <string>$BUILD_NUM</string>
  <key>CFBundleIconFile</key>                <string>TurboBird.icns</string>
  <key>NSHighResolutionCapable</key>         <true/>
  <key>LSMinimumSystemVersion</key>          <string>10.8</string>
  <key>LSApplicationCategoryType</key>       <string>public.app-category.developer-tools</string>
</dict>
</plist>
PLIST

# Build the icon from the project icon (PIL); failure is not critical
if [ -f "$ICO" ]; then
  python3 - "$ICO" "$APP/Contents/Resources/TurboBird.icns" <<'PY' || echo "NOTE: icon could not be generated"
import io, struct, sys
from PIL import Image
src = Image.open(sys.argv[1]); src.size = (256, 256); src = src.convert("RGBA")
sizes = {16: b"icp4", 32: b"icp5", 128: b"ic07", 256: b"ic08", 512: b"ic09", 1024: b"ic10"}
chunks = []
for px, typ in sorted(sizes.items()):
    img = src if px == 256 else src.resize((px, px), Image.LANCZOS)
    buf = io.BytesIO(); img.save(buf, format="PNG")
    d = buf.getvalue()
    chunks.append(typ + struct.pack(">I", len(d) + 8) + d)
data = b"icns" + struct.pack(">I", 8 + sum(len(c) for c in chunks)) + b"".join(chunks)
open(sys.argv[2], "wb").write(data)
PY
fi

# ZIP of the bundle - name ends with -v<version>.zip (updater requirement)
cd "$WORK"
rm -f "$REL_DIR/$EXE.zip"
zip -qry "$REL_DIR/$EXE.zip" TurboBird.app

rm -rf "$REL_DIR/TurboBird.app"
cp -a "$APP" "$REL_DIR/TurboBird.app"
echo "Bundle: $REL_DIR/TurboBird.app"
echo "ZIP   : $REL_DIR/$EXE.zip ($(stat -c%s "$REL_DIR/$EXE.zip") bytes)"
