#!/usr/bin/env bash
# Build and package vvComputer/cpmemu release archives for Linux, Windows and macOS.
#
# Usage: scripts/package-release.sh [options]
#
# Options:
#   -v, --version VER       Release version (default: git describe or date)
#   -b, --build-path DIR    Build output root (default: $BUILD_PATH or ~/dist/)
#   -o, --output DIR        Package output directory (default: <build-path>/release)
#   -p, --platform LIST     Comma-separated platforms: linux,win64,macos or all (default: all)
#       --skip-build        Package existing binaries without invoking lazbuild
#       --no-examples       Do not include the examples directory in cpmemu package
#       --clean             Remove existing archives for the selected projects/platforms first
#   -h, --help              Show this help
#
# Environment:
#   BUILD_PATH              Default build output root
#   LAZBUILD                Path to lazbuild
#   VERSION                 Default release version

set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BUILD_PATH="${BUILD_PATH:-$HOME/dist/}"
OUTPUT_DIR=""
VERSION="${VERSION:-}"
PLATFORMS="all"
DO_BUILD=1
INCLUDE_EXAMPLES=1
CLEAN=0
LAZBUILD_BIN="${LAZBUILD:-}"

usage() {
  sed -n '2,19p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
}

die() {
  echo "ERROR: $*" >&2
  exit 1
}

log() {
  echo "==> $*"
}

while [ $# -gt 0 ]; do
  case "$1" in
    -v|--version)
      [ $# -ge 2 ] || die "--version richiede un argomento"
      VERSION="$2"; shift 2 ;;
    -b|--build-path)
      [ $# -ge 2 ] || die "--build-path richiede un argomento"
      BUILD_PATH="$2"; shift 2 ;;
    -o|--output)
      [ $# -ge 2 ] || die "--output richiede un argomento"
      OUTPUT_DIR="$2"; shift 2 ;;
    -p|--platform)
      [ $# -ge 2 ] || die "--platform richiede un argomento"
      PLATFORMS="$2"; shift 2 ;;
    --skip-build)
      DO_BUILD=0; shift ;;
    --no-examples)
      INCLUDE_EXAMPLES=0; shift ;;
    --clean)
      CLEAN=1; shift ;;
    -h|--help)
      usage; exit 0 ;;
    *)
      die "opzione sconosciuta: $1 (usa --help)" ;;
  esac
done

[ -n "$OUTPUT_DIR" ] || OUTPUT_DIR="$BUILD_PATH/release"

if [ -z "$VERSION" ]; then
  if command -v git >/dev/null 2>&1 && git -C "$ROOT_DIR" rev-parse --git-dir >/dev/null 2>&1; then
    VERSION="$(git -C "$ROOT_DIR" describe --tags --always --dirty 2>/dev/null || true)"
  fi
  [ -n "$VERSION" ] || VERSION="$(date +%Y%m%d)"
fi
# Keep archive names filesystem-safe.
VERSION="$(printf '%s' "$VERSION" | tr ' /\\:' '-----')"

case "$PLATFORMS" in
  all) SELECTED_PLATFORMS=(linux win64 macos) ;;
  *)
    IFS=',' read -r -a SELECTED_PLATFORMS <<< "$PLATFORMS"
    ;;
esac

for p in "${SELECTED_PLATFORMS[@]}"; do
  case "$p" in
    linux|win64|macos) ;;
    *) die "piattaforma non valida: $p (ammessi: linux, win64, macos, all)" ;;
  esac
done

find_lazbuild() {
  if [ -n "$LAZBUILD_BIN" ]; then
    [ -x "$LAZBUILD_BIN" ] || die "LAZBUILD non eseguibile: $LAZBUILD_BIN"
    return
  fi
  if command -v lazbuild >/dev/null 2>&1; then
    LAZBUILD_BIN="$(command -v lazbuild)"
    return
  fi
  local candidate
  for candidate in \
    "$HOME/fpcupdeluxe/lazarus/lazbuild" \
    "/usr/bin/lazbuild" \
    "/usr/local/bin/lazbuild"; do
    if [ -x "$candidate" ]; then
      LAZBUILD_BIN="$candidate"
      return
    fi
  done
  die "lazbuild non trovato: installalo nel PATH o imposta LAZBUILD"
}

platform_target() {
  case "$1" in
    linux) echo "Release-Linux linux x86_64 - .tar.gz" ;;
    win64) echo "Release-Win64 win64 x86_64 .exe .zip" ;;
    macos) echo "Release-macOS macos x86_64 - .tar.gz" ;;
  esac
}

build_platform() {
  local platform="$1"
  local mode targetos ext archive
  read -r mode targetos _ ext archive <<< "$(platform_target "$platform")"

  find_lazbuild
  # Make the bundled FPC/Lazarus toolchain visible when present.
  if [ -d "$HOME/fpcupdeluxe/fpc/bin/x86_64-linux" ]; then
    export PATH="$HOME/fpcupdeluxe/fpc/bin/x86_64-linux:$HOME/fpcupdeluxe/lazarus:$PATH"
  fi

  local logdir="$BUILD_PATH/logs"
  mkdir -p "$logdir"

  local proj lpi log rc
  for proj in vvComputer cpmemu; do
    lpi="$ROOT_DIR/src/pascal/$proj/$proj.lpi"
    [ -f "$lpi" ] || die "progetto non trovato: $lpi"
    log="$logdir/release-${proj}-${mode}.log"
    local args=(--bm="$mode")
    # lazbuild does not apply the LCLWidgetType build-mode macro, so the
    # widgetset must be passed explicitly for macOS (cocoa; carbon is 32-bit only).
    if [ "$platform" = "macos" ]; then
      args+=(--ws=cocoa)
    fi
    log "Compilazione $proj [$mode]"
    set +e
    BUILD_PATH="$BUILD_PATH/" "$LAZBUILD_BIN" "${args[@]}" "$lpi" >"$log" 2>&1
    rc=$?
    set -e
    if [ $rc -ne 0 ]; then
      echo "--- ultime righe di $log ---" >&2
      tail -n 30 "$log" >&2
      die "compilazione fallita: $proj [$mode]"
    fi
  done
}

binary_path() {
  local project="$1" platform="$2"
  local mode targetos _ ext archive
  read -r mode targetos _ ext archive <<< "$(platform_target "$platform")"
  if [ "$ext" = "-" ]; then ext=""; fi
  echo "$BUILD_PATH/$project/$mode/$project$ext"
}

make_tar() {
  local archive="$1" base_dir="$2" item="$3"
  tar -czf "$archive" -C "$base_dir" "$item"
}

make_zip() {
  local archive="$1" base_dir="$2" item="$3"
  (cd "$base_dir" && zip -qr "$archive" "$item")
}

write_roms_readme() {
  cat > "$1/README.md" <<'EOF'
# DAI ROMs

The original DAI ROM files are not included in this release package.
Place the following files in this directory to run the DAI Personal Computer:

- `dai.bin`    - main DAI firmware ($C000-$DFFF)
- `dai00.bin`  - banked ROM 0 ($E000-$EFFF)
- `dai01.bin`  - banked ROM 1 ($E000-$EFFF)
- `dai02.bin`  - banked ROM 2 ($E000-$EFFF)
- `dai03.bin`  - banked ROM 3 ($E000-$EFFF)
- `daiio.bin`  - optional DCE/SD-DOS I/O ROM ($F000-$F7FF); needed for DCE=1/SD-DOS
- `nch.bin`    - DAI video character font used by the video renderer

Generic/Banked machines also use this directory as ROMDir and load
`bank_XXXX.bin` files (4 KB per bank, XXXX = bank number in hex), if configured.
EOF
}

package_vvcomputer() {
  local platform="$1"
  local label="$2" ext="$3" archive_ext="$4"
  local stage="$STAGE_DIR/vvComputer-${VERSION}-${label}"
  local name
  name="$(basename "$stage")"

  mkdir -p "$stage"
  cp "$(binary_path vvComputer "$platform")" "$stage/vvComputer$ext"
  cp "$ROOT_DIR/README.md" "$ROOT_DIR/LICENSE" "$stage/"
  # Copy the configuration tree without any ROMs contents and provide a
  # README explaining which ROM files the user must supply.
  local src_config="$ROOT_DIR/src/pascal/vvComputer/config"
  mkdir -p "$stage/config"
  tar -C "$src_config" --exclude='.gitkeep' --exclude='ROMs' --exclude='*/ROMs' -cf - . | tar -C "$stage/config" -xf -
  mkdir -p "$stage/config/DAI/ROMs"
  write_roms_readme "$stage/config/DAI/ROMs"
  # Every machine configuration must have ROMs, Disks, Tapes and Progs.
  # Missing/empty directories receive an empty placeholder file.
  local cfg_file machine_dir machine_subdir
  while IFS= read -r -d '' cfg_file; do
    machine_dir="$(dirname "$cfg_file")"
    for machine_subdir in ROMs Disks Tapes Progs; do
      mkdir -p "$machine_dir/$machine_subdir"
      if [ -z "$(ls -A "$machine_dir/$machine_subdir")" ]; then
        : > "$machine_dir/$machine_subdir/.gitkeep"
      fi
    done
  done < <(find "$stage/config" -mindepth 2 -maxdepth 2 -name config.ini -print0)

  local archive="$OUTPUT_DIR/$name.$archive_ext"
  if [ "$CLEAN" -eq 1 ]; then rm -f "$archive"; fi
  if [ "$archive_ext" = "zip" ]; then
    make_zip "$archive" "$STAGE_DIR" "$name"
  else
    make_tar "$archive" "$STAGE_DIR" "$name"
  fi
  log "Creato $archive"
}

package_cpmemu() {
  local platform="$1"
  local label="$2" ext="$3" archive_ext="$4"
  local stage="$STAGE_DIR/cpmemu-${VERSION}-${label}"
  local name
  name="$(basename "$stage")"

  mkdir -p "$stage"
  cp "$(binary_path cpmemu "$platform")" "$stage/cpmemu$ext"
  cp "$ROOT_DIR/README.md" "$ROOT_DIR/LICENSE" "$stage/"
  if [ "$INCLUDE_EXAMPLES" -eq 1 ]; then
    mkdir -p "$stage/examples"
    cp -a "$ROOT_DIR/examples/8080" "$stage/examples/8080"
  fi

  local archive="$OUTPUT_DIR/$name.$archive_ext"
  if [ "$CLEAN" -eq 1 ]; then rm -f "$archive"; fi
  if [ "$archive_ext" = "zip" ]; then
    make_zip "$archive" "$STAGE_DIR" "$name"
  else
    make_tar "$archive" "$STAGE_DIR" "$name"
  fi
  log "Creato $archive"
}

mkdir -p "$BUILD_PATH" "$OUTPUT_DIR"
BUILD_PATH="$(cd "$BUILD_PATH" && pwd)"
OUTPUT_DIR="$(cd "$OUTPUT_DIR" && pwd)"
STAGE_DIR="$(mktemp -d "${TMPDIR:-/tmp}/vvrelease.XXXXXX")"
trap 'rm -rf "$STAGE_DIR"' EXIT

log "Versione: $VERSION"
log "Build path: $BUILD_PATH"
log "Output: $OUTPUT_DIR"
log "Piattaforme: ${SELECTED_PLATFORMS[*]}"

if [ "$DO_BUILD" -eq 1 ]; then
  for platform in "${SELECTED_PLATFORMS[@]}"; do
    build_platform "$platform"
  done
fi

if printf '%s\n' "${SELECTED_PLATFORMS[@]}" | grep -qx win64; then
  command -v zip >/dev/null 2>&1 || die "zip non trovato (necessario per i pacchetti Windows)"
fi

for platform in "${SELECTED_PLATFORMS[@]}"; do
  read -r _ _ _ ext archive_ext <<< "$(platform_target "$platform")"
  if [ "$ext" = "-" ]; then ext=""; fi
  archive_ext="${archive_ext#.}"
  case "$platform" in
    linux) label="linux-x86_64" ;;
    win64) label="windows-x86_64" ;;
    macos) label="macos-x86_64" ;;
  esac
  for proj in vvComputer cpmemu; do
    bin="$(binary_path "$proj" "$platform")"
    [ -f "$bin" ] || die "binario non trovato: $bin (esegui senza --skip-build?)"
  done
  package_vvcomputer "$platform" "$label" "$ext" "$archive_ext"
  package_cpmemu "$platform" "$label" "$ext" "$archive_ext"
done

log "Pacchetti creati in $OUTPUT_DIR:"
find "$OUTPUT_DIR" -maxdepth 1 -type f \( -name "vvComputer-${VERSION}-*" -o -name "cpmemu-${VERSION}-*" \) -printf '  %f (%s bytes)\n' | sort
