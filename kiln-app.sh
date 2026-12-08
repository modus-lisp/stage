# kiln-app.sh -- how kiln builds stage's playground as an app (sourced by `kiln mac --app=stage' and `kiln ios --app=stage')
out=$KILN_STATE/stage
bundle_id=${MODUS_IOS_BUNDLE_ID:-org.modus-lisp.stage}
app_name="Stage"
entry='(stage-demo:main :touch t)'
mac_entry='(stage-demo:main)'
app_world=$KILN_ROOT/stage/demo/kiln-world.lisp
rotates=1
