#!/bin/bash

# ============================================
# TurboBird - Clean src directory
# ============================================

echo "🧹 Cleaning up src directory..."

# Delete all .bak files (backups)
find src -type f -name "*.bak" -delete
echo "  ✓ Deleted .bak files"

# Delete compiled binaries (.exe, .dll, .so)
find src -type f \( -name "*.exe" -o -name "*.dll" -o -name "*.so" \) -delete
echo "  ✓ Deleted .exe, .dll, .so files"

# Delete FPC/Lazarus build artifacts (always regenerated on build)
find src -type f \( -iname "*.ppu" -o -iname "*.o" -o -iname "*.a" \
  -o -iname "*.compiled" -o -iname "*.or" -o -iname "*.rsj" \) -delete
echo "  ✓ Deleted build artifacts (.ppu, .o, .a, .compiled, .or, .rsj)"

# NOTE: .lrs files are intentionally NOT deleted here.
# Formular .lrs are regenerated on build, but PACKAGE .lrs
# (pascalscript.lrs, registeruib.lrs, jvCSVBase.lrs) are NOT
# regenerable and are required for the component palette.
# Deleting them breaks the build. Keep this disabled.
#find src -type f -name "*.lrs" -delete
#echo "  ✓ Deleted .lrs files"

# Delete compiled .res resources (build output), but PROTECT the
# source .RES files that are NOT regenerable:
#   - QBBUTTON.RES                    (QueryBuilder button resource)
#   - PascalScript_RO_Glyphs.RES      (PascalScript glyphs)
#   - Install.RES                     (UIB DBExpress install resource)
# -iname is case-insensitive, so this is safe on Windows/macOS too.
find src -type f -iname "*.res" \
  ! -iname "QBBUTTON.RES" \
  ! -iname "PascalScript_RO_Glyphs.RES" \
  ! -iname "Install.RES" \
  -delete
echo "  ✓ Deleted .res files (source .RES protected)"

# .zip files are kept (do nothing)

echo "✅ Cleanup completed"
