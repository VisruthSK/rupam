#!/usr/bin/env bash
set -uo pipefail
out=$PWD/profile
timed() {
  local name=$1 start=$EPOCHREALTIME
  shift
  "$@" > "$out/last.log" 2>&1
  local status=$?
  python3 -c "import sys;print(sys.argv[1], 'status', sys.argv[2], 'seconds', round(float(sys.argv[4])-float(sys.argv[3]),1))" \
    "$name" "$status" "$start" "$EPOCHREALTIME" | tee -a "$out/totals.txt"
  [ "$status" = 0 ] || tail -20 "$out/last.log" > "$out/$name.failed"
}
recheckout() {
  git ls-files -z -- lib bin test reference docs dev | xargs -0 rm -f
  git checkout -qf -- .
}
restore() {
  rm -rf _build
  recheckout
  timed "$1" tar --zstd -xf "$RUNNER_TEMP/build.tar.zst"
}
rm -rf _build
timed cold-all dune build @all
timed save-build tar --zstd -cf "$RUNNER_TEMP/build.tar.zst" _build
du -sh _build "$RUNNER_TEMP/build.tar.zst" >> "$out/totals.txt"
restore unpack
timed restored-unchanged dune build @all
for file in display elaborate fact; do
  [ -f "lib/$file.ml" ] || continue
  restore unpack
  printf '\nlet () = ignore (Sys.opaque_identity 0)\n' >> "lib/$file.ml"
  timed "restored-$file" dune build @all
done
restore unpack
timed integration-first uv run --locked dune build @integration
timed integration-again uv run --locked dune build @integration
tar --zstd -cf "$RUNNER_TEMP/build.tar.zst" _build
restore unpack
timed integration-restored uv run --locked dune build @integration
uv run --locked python3 scripts/study_share.py >> "$out/totals.txt" 2>&1
