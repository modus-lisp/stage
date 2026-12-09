#!/bin/sh
# android-apk.sh IMAGE OUT.apk [test] [gpu-check|storybook] [prof] [vr] [xrsim] [emissary] -- stage's playground as an
# Android app
# (demo/android.lisp): vessel's host/android/build-apk.sh with the files it loads packed as assets, from the workspace
# stage is in (VESSEL_WORKSPACE, else the directory above stage).  IMAGE is modus's Linux AArch64 CLI.  "test" adds the
# asset stage-test (demo/android-test.lisp checks the running game: "== " lines in logcat); "gpu-check" draws
# demo/gpu-check.lisp's scene instead of the playground, "storybook" demo/storybook.lisp's (every part of stage, a
# station each).  "prof" profiles the game's thread for STAGE_PROF_FRAMES frames (default 300; STAGE_PROF_WALL=1 in real
# time, waits included) with modus's tools/prof: prof.samples in /sdcard/Android/data/PACKAGE/files/ (adb pull, no
# root).  "vr" makes a headset's app (a Quest's: OpenXR, the playground's XR rig); "xrsim" with it packs vessel's xrsim
# as the runtime, a headset with no hardware for an emulator, played by demo/vr-test.script, its frames dumped as
# xr-NNN.ppm in the app's data dir.  "emissary" packs emissary (and cl-nostr, its crypto and Quicklisp's
# bordeaux-threads) and runs one in the app: requests from its principals, as NIP-17 DMs on the relay
# STAGE_EMISSARY_RELAY, are evaluated in the running game between frames (emissary:local-eval).  EMISSARY_DIR holds its
# emissary.key and allow.txt (the principals); they are packed into the APK, so this is for a development
# build.  KILN_QL: Quicklisp's software dir (default ~/quicklisp/...).
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
STAGE=$(cd "$HERE/.." && pwd)
WS=${VESSEL_WORKSPACE:-$(dirname "$STAGE")}
A=$(mktemp -d); trap 'rm -rf "$A"' EXIT
mkdir -p "$A/vessel/src" "$A/modus/net" "$A/json-simple/src" "$A/stage/src" "$A/stage/kiln" "$A/stage/demo"
for f in android-jni android-host android-ui-widgets qr android-ui-app android-services ios-swift \
         mac-window gpu gamepad sound xr; do
  cp "$WS/vessel/src/$f.lisp" "$A/vessel/src/"
done
cp "$WS/modus/net/term.lisp" "$A/modus/net/"
cp "$WS/json-simple/src/"*.lisp "$A/json-simple/src/"
cp "$STAGE/src/"*.lisp "$STAGE/src/LICENSE-Liberation.txt" "$A/stage/src/"
cp "$STAGE/kiln/kiln.lisp" "$A/stage/kiln/"
cp "$STAGE/demo/playground.lisp" "$STAGE/demo/gpu-check.lisp" "$STAGE/demo/storybook.lisp" "$STAGE/demo/android-test.lisp" \
   "$A/stage/demo/"
for opt in "${3:-}" "${4:-}" "${5:-}" "${6:-}" "${7:-}"; do
  case $opt in
    "") ;;
    test) echo test > "$A/stage-test" ;;
    gpu-check) echo gpu-check > "$A/stage-scene" ;;
    storybook) echo storybook > "$A/stage-scene" ;;
    prof) echo "${STAGE_PROF_FRAMES:-300}${STAGE_PROF_WALL:+ wall}" > "$A/stage-prof"
          mkdir -p "$A/modus/tools/prof"; cp "$WS/modus/tools/prof/prof.lisp" "$A/modus/tools/prof/" ;;
    vr) echo vr > "$A/stage-vr"; export MODUS_ANDROID_VR=1 ;;
    xrsim) sh "$WS/vessel/host/xrsim/build.sh" android >&2
           export MODUS_ANDROID_XRSIM="$WS/vessel/host/xrsim/libxrsim.so"
           cp "$STAGE/demo/vr-test.script" "$A/"
           printf 'XRSIM_SCRIPT=@vr-test.script\nXRSIM_LOG=@xrsim.log\nXRSIM_DUMP=@xr\nXRSIM_DUMP_FRAMES=%s\nXRSIM_SIZE=%s\n' \
             "${XRSIM_DUMP_FRAMES:-30,100,150,200,260}" "${XRSIM_SIZE:-480x528}" > "$A/xrsim.env" ;;
    emissary)
      : "${EMISSARY_DIR:?emissary needs EMISSARY_DIR (emissary.key, allow.txt)}" "${STAGE_EMISSARY_RELAY:?emissary needs STAGE_EMISSARY_RELAY}"
      for r in natrium secp256k1-fast seal cl-transport cl-nostr json-simple bobbin emissary; do
        rsync -a --exclude '.*' --exclude bench --exclude '*.fasl' "$WS/$r" "$A/"
      done
      QL=${KILN_QL:-$HOME/quicklisp/dists/quicklisp/software}
      mkdir -p "$A/ql"
      for q in bordeaux-threads alexandria global-vars trivial-features trivial-garbage cl-base64; do
        d=$(ls -d "$QL/$q"-* 2>/dev/null | tail -1)
        [ -n "$d" ] || { echo "android-apk.sh: no $q in $QL" >&2; exit 1; }
        rsync -a --exclude '.*' "$d" "$A/ql/"
      done
      mkdir -p "$A/emissary-config"
      cp "$EMISSARY_DIR/emissary.key" "$EMISSARY_DIR/allow.txt" "$A/emissary-config/"
      echo "$STAGE_EMISSARY_RELAY" > "$A/stage-emissary" ;;
    *) echo "android-apk.sh: test, gpu-check, storybook, prof, vr, xrsim, emissary, or nothing" >&2; exit 2 ;;
  esac
done
MODUS_ANDROID_ASSETS=$A sh "$WS/vessel/host/android/build-apk.sh" "$1" "$2" "$STAGE/demo/android.lisp"
