#!/bin/bash
# This script builds BOXER Godot WASM on macOS. Run it from the root of the
# boxer-sunrise checkout:
#
#   ./scripts/godot-wasm-build.sh           # debug build (the default)
#   ./scripts/godot-wasm-build.sh release   # release build
#
# Prerequisites (one time):
#  - emsdk 6.0.12 installed and activated in ~/code/emsdk
#  - Host ECL 26.6.0 installed in /usr/local
#  - ECL cross-built for wasm into ~/code/ecl/ecl-emscripten, compiled to match
#    Godot's web build. From ~/code/ecl:
#
#      source ~/code/emsdk/emsdk_env.sh
#      export ECL_TO_RUN=/usr/local/bin/ecl
#      rm -rf build    # ECL builds in here; start clean so nothing keeps old flags
#      CFLAGS="-g -O2 -pthread -sSUPPORT_LONGJMP=wasm -fno-exceptions" \
#      LDFLAGS="-pthread -sSUPPORT_LONGJMP=wasm" \
#      emconfigure env HOST_CC=/usr/bin/cc CC_FOR_BUILD=/usr/bin/cc ./configure \
#        --host=wasm32-unknown-emscripten --build=aarch64-apple-darwin24.6.0 \
#        --with-cross-config=$PWD/src/util/wasm32-unknown-emscripten.cross_config \
#        --prefix=$PWD/ecl-emscripten --disable-shared --with-tcp=no --with-cmp=no \
#        --enable-threads=no
#      emmake make -j$(sysctl -n hw.ncpu) && emmake make install
#
#    -pthread                Godot's web build is threaded, so every linked
#                            object needs atomics (ECL's own threads stay off).
#    -sSUPPORT_LONGJMP=wasm  Godot forces wasm longjmp (since 4.3), and the
#                            wasm and JS longjmp modes can't be mixed.
#    -fno-exceptions         bdwgc adds -fexceptions, which emcc turns into JS
#                            exceptions, which conflict with wasm longjmp.
#    HOST_CC/CC_FOR_BUILD    emconfigure points HOST_CC at emsdk's wasm-only
#                            clang, but GMP needs a native compiler.
#
# TODO
# Clean up the /tmp stuff from asdf-cc.lisp and other non-relative paths to the project

set -e

BUILD=${1:-debug}
case "$BUILD" in
  debug|release) ;;
  *) echo "usage: $0 [debug|release]"; exit 1 ;;
esac

clear; clear
read -p "Starting Godot WASM ${BUILD} build... [ENTER]"
echo $(pwd)

export EMSDK_QUIET=1
source ~/code/emsdk/emsdk_env.sh
export ECL_TO_RUN=/usr/local/bin/ecl
# Compiler flags and ECL header location for cross-compiling boxercore.
export ECL_WASM_TARGET_INFO=$HOME/code/ecl/ecl-emscripten/target-info.lsp

# Builds liblibboxercore.a, which boxwin/godot/modules/boxer/SCsub links from
# the cc cache (it mirrors this checkout's absolute path).
# The archive is deleted first because emar adds and replaces members but never
# removes them, so files dropped from the .asd would otherwise stay linked in.
# The compiled objects are kept, so this only re-archives them.
# If the ECL build flags change, delete all of ./ecl-cc-cache instead: ASDF only
# recompiles when sources change, so it would reuse objects built the old way.
BOXERCORE_LIB="./ecl-cc-cache$PWD/embedded/liblibboxercore.a"
rm -f "$BOXERCORE_LIB"
${ECL_TO_RUN} --load ./scripts/static-wasm-lib.lisp
[ -f "$BOXERCORE_LIB" ] || { echo "boxercore build failed: $BOXERCORE_LIB was not created"; exit 1; }

[ -d godot-wasm ] || git clone --branch 4.7.2-stable https://github.com/godotengine/godot.git godot-wasm
read -p "Going to move to godot-wasm and build now... [ENTER]"
pushd ./godot-wasm/
# Writes bin/godot.web.template_${BUILD}.wasm32.zip, which the Web preset in
# export_presets.cfg uses as its custom template.
scons custom_modules=../boxwin/godot/modules/ platform=web target=template_${BUILD}
popd

read -p "Run web export from Godot project [ENTER]"
mkdir -p ./html-exports
# The stock editor (same version as godot-wasm, 4.7.2) packages the project
# with the custom web templates set in export_presets.cfg.
# The output path must be absolute, because --path changes the working directory.
/Applications/Godot.app/Contents/MacOS/Godot --headless --path ./boxwin/godot/Boxer/ \
  --export-${BUILD} "Web" "$PWD/html-exports/index.html"

# Threaded web builds need cross-origin isolation headers, which Godot's
# serve.py sends (a plain static file server won't work). Ctrl-C stops it.
read -p "Serve html-exports at http://localhost:8060 and open a browser? [y/N] " serve_answer
if [[ "$serve_answer" == [yY]* ]]; then
  python3 ./godot-wasm/platform/web/serve.py -r "$PWD/html-exports"
fi
