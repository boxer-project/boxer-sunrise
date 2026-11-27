#!/bin/bash
# This script builds BOXER Godot WASM on macOS. Run it from the root of the
# boxer-sunrise checkout.
#
# Prerequisites (one time):
#  - emsdk 6.0.12 installed and activated in ~/code/emsdk
#  - Host ECL 26.6.0 installed in /usr/local
#  - ECL cross-built for wasm into ~/code/ecl/ecl-emscripten, compiled to match
#    Godot's web build. From ~/code/ecl:
#
#      export ECL_TO_RUN=/usr/local/bin/ecl
#      CFLAGS="-g -O2 -pthread -sSUPPORT_LONGJMP=wasm -fno-exceptions" \
#      LDFLAGS="-pthread -sSUPPORT_LONGJMP=wasm" \
#      emconfigure env HOST_CC=/usr/bin/cc CC_FOR_BUILD=/usr/bin/cc ./configure \
#        --host=wasm32-unknown-emscripten --build=aarch64-apple-darwin24.6.0 \
#        --with-cross-config=$PWD/src/util/wasm32-unknown-emscripten.cross_config \
#        --prefix=$PWD/ecl-emscripten --disable-shared --with-tcp=no --with-cmp=no \
#        --enable-threads=no
#      emmake make && emmake make install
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

clear; clear
read -p "Starting Godot WASM Build... [ENTER]"
echo $(pwd)

export EMSDK_QUIET=1
source ~/code/emsdk/emsdk_env.sh
export ECL_TO_RUN=/usr/local/bin/ecl
# Compiler flags and ECL header location for cross-compiling boxercore.
export ECL_WASM_TARGET_INFO=$HOME/code/ecl/ecl-emscripten/target-info.lsp

# Builds ./ecl-cc-cache/<this dir>/embedded/liblibboxercore.a, which
# boxwin/godot/modules/boxer/SCsub links from there.
# If the ECL build flags change, delete ./ecl-cc-cache first: ASDF only
# recompiles when sources change, so it would reuse objects built the old way.
${ECL_TO_RUN} --load ./scripts/static-wasm-lib.lisp

[ -d godot-wasm ] || git clone --branch 4.7.2-stable https://github.com/godotengine/godot.git godot-wasm
read -p "Going to move to godot-wasm and build now... [ENTER]"
pushd ./godot-wasm/
scons custom_modules=../boxwin/godot/modules/ platform=web target=template_release
popd

read -p "Run web export from Godot project [ENTER]"
mkdir -p ./html-exports
# The stock editor (same version as godot-wasm, 4.7.2) packages the project
# with the custom web templates set in export_presets.cfg.
# The output path must be absolute, because --path changes the working directory.
/Applications/Godot.app/Contents/MacOS/Godot --headless --path ./boxwin/godot/Boxer/ \
  --export-release "Web" "$PWD/html-exports/index.html"
