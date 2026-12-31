#!/bin/bash
# darwin_release_after.sh
#
# ExecuteAfter chain for BuildMode x86_64-darwin64-cocoa-release.
# Lazarus stores only ONE command in <ExecuteAfter>, so both steps are
# chained here:
#
#   1) choose_target_script.sh  -> handle script: rename, strip, zip
#   2) make_darwin_bundle.sh    -> real .app bundle + updater-compatible zip
#
# Order matters: the handle script overwrites the zip with the bare binary,
# so the bundle step has to run afterwards.
#
# Exit code: the one of the handle script, so failures there stay visible.
# Bundling problems are reported but do not fail the build.

SRC_DIR="$(cd "$(dirname "$0")" && pwd)"
TARGET="${1:-}"

if [ ! -x "$SRC_DIR/choose_target_script.sh" ]; then
  echo "WARNING: choose_target_script.sh not executable - post-processing skipped"
  exit 0
fi

if [ -n "$TARGET" ]; then
  "$SRC_DIR/choose_target_script.sh" "$TARGET"
else
  "$SRC_DIR/choose_target_script.sh"
fi
RC=$?

if [ -x "$SRC_DIR/make_darwin_bundle.sh" ]; then
  "$SRC_DIR/make_darwin_bundle.sh" || echo "WARNING: macOS app bundle could not be created"
else
  echo "WARNING: make_darwin_bundle.sh missing - no macOS app bundle created"
fi

exit $RC
