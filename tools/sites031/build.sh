set -eu
PORT=$(realpath "$PORT")
d=$(mktemp -d)
trap 'rm -rf "$d"' EXIT
out=$PWD
cp "$PORT"/{siphash,symbol,proj,history}.ml "$d"
cd "$d"
for mode in time count; do
 cp "$PORT/engine.ml" .
 cp "$out/sites.ml" .
 if [ "$mode" = count ];then
  sed -i '/count vertices/a\  visited := !visited + high - low;' sites.ml
 fi
 ocamlopt -I +unix unix.cmxa siphash.ml symbol.ml proj.ml history.ml engine.ml sites.ml -o "$out/$mode-run"
done
