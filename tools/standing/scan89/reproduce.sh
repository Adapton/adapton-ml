#!/bin/bash
# Run from an adapton-ml checkout of the research revision.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
(cd "$here" && sha256sum -c sources.sha256)
work=$(mktemp -d)
echo "Scratch directory $work"
git archive HEAD | tar -x -C "$work"
cd "$work"
mkdir -p tools/standing/editor89 scan89
cp "$here"/input/* tools/standing/editor89/
cp "$here"/*.py scan89/
python3 scan89/build.py
dune build --profile release scan89
for script in run sweep deep; do
  taskset -c 0 python3 "scan89/$script.py" >"scan89/$script.log"
done
python3 scan89/summary.py
python3 scan89/view.py
