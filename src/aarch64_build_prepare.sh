#!/bin/bash
# aarch64_build_prepare.sh
#
# Makes sure the PascalScript assembler object exists before an aarch64 build.
# arm64.inc includes it via {$L arm64sysv-linux.o}; if the file is missing the
# link step fails with:
#   Warning: (9011) Object arm64sysv-linux.o not found, Linking may fail !
#   aarch64-linux-ld: cannot find arm64sysv-linux.o
# The object is therefore rebuilt from arm64sysv.S when needed.
#
# The compiler can be overridden with the environment variable AARCH64_CC.
set -e

SRC_DIR="$(cd "$(dirname "$0")" && pwd)"
PS_DIR="$SRC_DIR/components/PascalScript/Source"
OBJ="$PS_DIR/arm64sysv-linux.o"
ASM="$PS_DIR/arm64sysv.S"
CC="${AARCH64_CC:-$(command -v aarch64-linux-gcc || echo /home/maurog/Programme/Lazarus_2.2.6/cross/bin/aarch64-linux/aarch64-linux-gcc)}"

if [ -f "$ASM" ] && [ ! -f "$OBJ" ]; then
  if [ -x "$CC" ]; then
    echo "arm64sysv-linux.o missing - assembling from arm64sysv.S"
    "$CC" -c "$ASM" -o "$OBJ"
    echo "arm64sysv-linux.o recreated: $(stat -c%s "$OBJ") bytes"
  else
    echo "WARNING: $CC not found - cannot create arm64sysv-linux.o" >&2
  fi
fi

if [ -x "$SRC_DIR/gen_versions_scripts.sh" ]; then
  cd "$SRC_DIR"
  "$SRC_DIR/gen_versions_scripts.sh"
fi
