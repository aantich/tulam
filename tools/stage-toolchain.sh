#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
LLVM_ROOT="${TULAM_LLVM_ROOT:-}"
LLD_ROOT="${TULAM_LLD_ROOT:-}"
OUTPUT_ROOT="${TULAM_TOOLCHAIN_OUTPUT:-}"
PINNED_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/llvm-version.txt")"
PROTOCOL_VERSION="$(tr -d '[:space:]' < "$ROOT/toolchain/jit-protocol-version.txt")"

if [[ -z "$LLVM_ROOT" || -z "$OUTPUT_ROOT" ]]; then
  echo "TULAM_LLVM_ROOT and TULAM_TOOLCHAIN_OUTPUT are required." >&2
  exit 1
fi
if [[ -e "$OUTPUT_ROOT" ]]; then
  echo "Refusing to overwrite existing toolchain output: $OUTPUT_ROOT" >&2
  exit 1
fi
if [[ -z "$LLD_ROOT" ]]; then
  LLD_ROOT="$(cd "$(dirname "$LLVM_ROOT")" && pwd)/lld"
fi

BUILD_ROOT="$(mktemp -d -t tulam-toolchain-build.XXXXXX)"
trap 'rm -rf "$BUILD_ROOT"' EXIT

TULAM_LLVM_ROOT="$LLVM_ROOT" \
TULAM_LLD_ROOT="$LLD_ROOT" \
TULAM_TOOLCHAIN_OUTPUT="$BUILD_ROOT" \
  "$ROOT/tools/build-jit-worker.sh"

mkdir -p "$OUTPUT_ROOT/bin" "$OUTPUT_ROOT/lib" "$OUTPUT_ROOT/share"
cp "$BUILD_ROOT/bin/tulam-jit-worker" "$OUTPUT_ROOT/bin/tulam-jit-worker"
cp "$BUILD_ROOT/lib/tlm_runtime.bc" "$OUTPUT_ROOT/lib/tlm_runtime.bc"
if [[ -d "$BUILD_ROOT/lib/platform" ]]; then
  cp -R "$BUILD_ROOT/lib/platform" "$OUTPUT_ROOT/lib/platform"
fi

case "$(uname -s)" in
  Darwin)
    PLATFORM="darwin"
    LLD_SOURCE="$LLD_ROOT/bin/ld64.lld"
    COMPILE_ARGUMENTS='["-nostdlib++"]'
    LINK_SEARCH_PATHS='["lib/platform"]'
    LINK_LIBRARIES='[]'
    ;;
  Linux)
    PLATFORM="linux"
    LLD_SOURCE="$LLD_ROOT/bin/ld.lld"
    COMPILE_ARGUMENTS='[]'
    LINK_SEARCH_PATHS='[]'
    LINK_LIBRARIES='["m"]'
    ;;
  *)
    echo "Unsupported release-toolchain platform: $(uname -s)" >&2
    exit 1
    ;;
esac
case "$(uname -m)" in
  arm64|aarch64) ARCHITECTURE="aarch64" ;;
  x86_64|amd64) ARCHITECTURE="x86_64" ;;
  *) ARCHITECTURE="$(uname -m)" ;;
esac

cp -L "$LLVM_ROOT/bin/clang++" "$OUTPUT_ROOT/bin/clang++"
cp -L "$LLD_SOURCE" "$OUTPUT_ROOT/bin/$(basename "$LLD_SOURCE")"

RESOURCE_DIR="$($LLVM_ROOT/bin/clang++ --print-resource-dir)"
RESOURCE_VERSION="$(basename "$RESOURCE_DIR")"
COMPILER_RT="$($LLVM_ROOT/bin/clang++ -print-libgcc-file-name)"
if [[ ! -f "$COMPILER_RT" || "$COMPILER_RT" != "$RESOURCE_DIR/"* ]]; then
  echo "Could not locate the pinned Clang runtime archive under $RESOURCE_DIR" >&2
  exit 1
fi
COMPILER_RT_RELATIVE="${COMPILER_RT#"$RESOURCE_DIR/"}"
mkdir -p "$OUTPUT_ROOT/lib/clang/$RESOURCE_VERSION/$(dirname "$COMPILER_RT_RELATIVE")"
cp "$COMPILER_RT" \
  "$OUTPUT_ROOT/lib/clang/$RESOURCE_VERSION/$COMPILER_RT_RELATIVE"

if [[ "$PLATFORM" == "darwin" ]]; then
  stage_darwin_dependencies() {
    local targets=(
      "$OUTPUT_ROOT/bin/tulam-jit-worker|$OUTPUT_ROOT/bin/tulam-jit-worker"
      "$OUTPUT_ROOT/bin/clang++|$LLVM_ROOT/bin/clang++"
      "$OUTPUT_ROOT/bin/$(basename "$LLD_SOURCE")|$LLD_SOURCE"
    )
    local index=0
    while [[ $index -lt ${#targets[@]} ]]; do
      local pair="${targets[$index]}"
      local staged="${pair%%|*}"
      local original="${pair#*|}"
      index=$((index + 1))
      while IFS= read -r dependency; do
        case "$dependency" in
          /usr/lib/*|/System/*|@loader_path/*|@executable_path/*) continue ;;
        esac
        local source="$dependency"
        if [[ "$dependency" == @rpath/* ]]; then
          local base="${dependency##*/}"
          source=""
          for candidate in \
            "$(dirname "$original")/../lib/$base" \
            "$LLVM_ROOT/lib/$base" "$LLD_ROOT/lib/$base"; do
            if [[ -f "$candidate" ]]; then
              source="$candidate"
              break
            fi
          done
          if [[ -z "$source" ]]; then
            echo "Could not resolve $dependency required by $original" >&2
            exit 1
          fi
        fi
        if [[ ! -f "$source" ]]; then
          echo "Missing dynamic dependency $source required by $original" >&2
          exit 1
        fi
        local destination="$OUTPUT_ROOT/lib/$(basename "$source")"
        if [[ ! -f "$destination" ]]; then
          cp -L "$source" "$destination"
          targets+=("$destination|$source")
        fi
      done < <(otool -L "$staged" | tail -n +2 | awk '{print $1}')
    done

    local relocatables=(
      "$OUTPUT_ROOT/bin/tulam-jit-worker"
      "$OUTPUT_ROOT/bin/clang++"
      "$OUTPUT_ROOT/bin/$(basename "$LLD_SOURCE")"
    )
    while IFS= read -r dylib; do
      relocatables+=("$dylib")
    done < <(find "$OUTPUT_ROOT/lib" -maxdepth 1 -type f -name '*.dylib' -print)

    local staged
    for staged in "${relocatables[@]}"; do
      codesign --remove-signature "$staged" >/dev/null 2>&1 || true
      while IFS= read -r dependency; do
        case "$dependency" in
          /usr/lib/*|/System/*|@rpath/*|@loader_path/*|@executable_path/*) continue ;;
        esac
        install_name_tool -change "$dependency" \
          "@rpath/$(basename "$dependency")" "$staged"
      done < <(otool -L "$staged" | tail -n +2 | awk '{print $1}')
      if [[ "$staged" == "$OUTPUT_ROOT/lib/"*.dylib ]]; then
        install_name_tool -id "@rpath/$(basename "$staged")" "$staged"
        if ! otool -l "$staged" | grep -q '@loader_path$'; then
          install_name_tool -add_rpath '@loader_path' "$staged"
        fi
      elif ! otool -l "$staged" | grep -q '@loader_path/../lib'; then
          install_name_tool -add_rpath '@loader_path/../lib' "$staged"
      fi
      codesign --force --sign - "$staged" >/dev/null 2>&1
    done
  }
  stage_darwin_dependencies
else
  if ! command -v patchelf >/dev/null 2>&1; then
    echo "patchelf is required to stage a self-contained Linux toolchain." >&2
    exit 1
  fi
  targets=("$OUTPUT_ROOT/bin/tulam-jit-worker" "$OUTPUT_ROOT/bin/clang++"
    "$OUTPUT_ROOT/bin/$(basename "$LLD_SOURCE")")
  index=0
  while [[ $index -lt ${#targets[@]} ]]; do
    staged="${targets[$index]}"
    index=$((index + 1))
    while IFS= read -r dependency; do
      name="$(awk '{print $1}' <<<"$dependency")"
      source="$(awk '{print $3}' <<<"$dependency")"
      case "$name" in
        linux-vdso*|ld-linux*|libc.so*|libm.so*|libpthread.so*|libdl.so*|librt.so*)
          continue
          ;;
      esac
      [[ -f "$source" ]] || continue
      destination="$OUTPUT_ROOT/lib/$(basename "$source")"
      if [[ ! -f "$destination" ]]; then
        cp -L "$source" "$destination"
        targets+=("$destination")
      fi
    done < <(ldd "$staged" | grep '=>')
  done
  relocatables=(
    "$OUTPUT_ROOT/bin/tulam-jit-worker"
    "$OUTPUT_ROOT/bin/clang++"
    "$OUTPUT_ROOT/bin/$(basename "$LLD_SOURCE")"
  )
  while IFS= read -r library; do
    relocatables+=("$library")
  done < <(find "$OUTPUT_ROOT/lib" -maxdepth 1 -type f \
    \( -name '*.so' -o -name '*.so.*' \) -print)
  for staged in "${relocatables[@]}"; do
    if [[ "$staged" == "$OUTPUT_ROOT/bin/"* ]]; then
      patchelf --set-rpath '$ORIGIN/../lib' "$staged"
    else
      patchelf --set-rpath '$ORIGIN' "$staged"
    fi
  done
fi

LLD_NAME="$(basename "$LLD_SOURCE")"
cat > "$OUTPUT_ROOT/manifest.json" <<EOF
{
  "schemaVersion": 3,
  "llvmVersion": "$PINNED_VERSION",
  "jitProtocol": $PROTOCOL_VERSION,
  "platform": "$PLATFORM",
  "architecture": "$ARCHITECTURE",
  "jitWorker": "bin/tulam-jit-worker",
  "clangXX": "bin/clang++",
  "lld": "bin/$LLD_NAME",
  "runtimeArtifact": "lib/tlm_runtime.bc",
  "compileArguments": $COMPILE_ARGUMENTS,
  "linkSearchPaths": $LINK_SEARCH_PATHS,
  "linkLibraries": $LINK_LIBRARIES,
  "developmentBundle": false
}
EOF

"$ROOT/tools/audit-toolchain.sh" "$OUTPUT_ROOT"
echo "Staged self-contained Tulam toolchain at $OUTPUT_ROOT"
