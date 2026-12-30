#!/usr/bin/env bash
# Put together the folder a container host builds the read-only tool server from.
#
#   agent/hosted/build_folder.sh [--public-source] <new folder> <name>=<report> [<name>=<report> ...]
#
# <report> is the report folder of a finished run (the folder that holds manifest.json);
# <name> is what the analysis is called on the server (the fit is then `atlas/<name>`).
# The folders that fetch_atlas.sh writes are laid out like such reports.
#
# The new folder gets
#   Dockerfile     as in this folder
#   README.md      folder_README.md of this folder: what the folder and the server are
#   pipeline/      the part of this pipeline the server needs: bin/flare-tools, R/, the trait
#                  catalogue, the instruction text, the workflow texts, the gateway, the licence
#   atlas/<name>/  per analysis manifest.json, status.json, run_spec.yaml and tables/
#                  (no figures, no fit, no logs, no page)
#   CONTENTS.txt   the version of the pipeline, the analyses, and every file with its size
#                  and SHA-256
#
# The folder builds on its own: the Dockerfile needs nothing outside it.
#
# The folder is then looked through, and the script ends with status 1 when a file holds the
# login name or the home directory of whoever runs the script, or a path that looks like one
# of a cluster (compressed tables are looked into as well). Everything in the folder is public
# once the server is: this is the last look before that.
#
# --public-source says that everything that goes into the folder is public already (a
# public repository and published files, put together by a build service). The login name
# and the home directory of whoever runs the script are then not looked for: on such a
# service they are those of the service, and its login name is an ordinary word.
#
# Nothing is sent anywhere: deploying the folder is a step of its own, by hand
# (agent/hosted/README.md).
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
home="$(cd "$here/../.." && pwd)"
public_source=0
if [ "${1:-}" = "--public-source" ]; then public_source=1; shift; fi
if [ $# -lt 2 ]; then sed -n 2,8p "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 2; fi
out="$1"; shift
if [ -e "$out" ] && [ -n "$(ls -A "$out" 2>/dev/null)" ]; then echo "$out is not empty; give a new folder."; exit 2; fi
mkdir -p "$out"
out="$(cd "$out" && pwd)"

# The pipeline: only what `flare-tools serve --read-only` and the gateway read.
mkdir -p "$out/pipeline/bin" "$out/pipeline/R" "$out/pipeline/catalogue" \
         "$out/pipeline/tests/agent" "$out/pipeline/agent/workflows" "$out/pipeline/agent/hosted"
cp "$home/bin/flare-tools" "$out/pipeline/bin/"
chmod +x "$out/pipeline/bin/flare-tools"
cp "$home"/R/*.R "$out/pipeline/R/"
cp "$home/catalogue/traits.tsv" "$home/catalogue/sources.json" "$out/pipeline/catalogue/"
cp "$home/tests/agent/instructions.md" "$out/pipeline/tests/agent/"
cp "$home"/agent/workflows/*.md "$out/pipeline/agent/workflows/"
cp "$here/gateway.py" "$out/pipeline/agent/hosted/"
cp "$home/VERSION" "$home/LICENSE" "$out/pipeline/"
cp "$here/Dockerfile" "$out/Dockerfile"
cp "$here/folder_README.md" "$out/README.md"

# The analyses.
names=()
for pair in "$@"; do
  name="${pair%%=*}"; report="${pair#*=}"
  if [ "$name" = "$pair" ] || ! [[ "$name" =~ ^[A-Za-z0-9][A-Za-z0-9._-]*$ ]]; then
    echo "Give every analysis as <name>=<report folder>; got: $pair"; exit 2
  fi
  for needed in manifest.json status.json run_spec.yaml tables; do
    [ -e "$report/$needed" ] || { echo "$report has no $needed: not the report folder of a finished run."; exit 2; }
  done
  mkdir -p "$out/atlas/$name/tables"
  cp "$report/manifest.json" "$report/status.json" "$report/run_spec.yaml" "$out/atlas/$name/"
  for table in "$report"/tables/*; do
    [ -f "$table" ] && cp "$table" "$out/atlas/$name/tables/"
  done
  names+=("$name")
done

# What is in it.
{
  echo "The read-only tool server of the FLARE pipeline: what this folder holds."
  echo "pipeline: version $(cat "$home/VERSION")"
  echo "put together: $(date -u '+%Y-%m-%d') (UTC)"
  echo "analyses: ${names[*]}"
  echo
  echo "bytes  sha256  file"
  (cd "$out" && find . -type f ! -name CONTENTS.txt | LC_ALL=C sort | while IFS= read -r file; do
     echo "$(stat -c %s "$file")  $(sha256sum "$file" | cut -d' ' -f1)  ${file#./}"
   done)
} > "$out/CONTENTS.txt"

# The look through the folder.
problems=0
login="$(id -un)"
own_home="$(cd ~ && pwd)"
machine_path="/(oscar|users|gpfs|scratch|nfs)/[A-Za-z0-9_]"
if [ "$public_source" = 1 ]; then
  pattern="$machine_path"
  looked_for="no path of a machine in any file (the source is public: no login name looked for)"
else
  pattern="(^|[^A-Za-z0-9])${login}([^A-Za-z0-9]|\$)|${own_home}|${machine_path}"
  looked_for="no login name and no path of a machine in any file"
fi
while IFS= read -r file; do
  case "$file" in
    *.gz) hits="$(gzip -dc "$file" | grep -c -E "$pattern" || true)" ;;
    *)    hits="$(grep -c -E "$pattern" "$file" || true)" ;;
  esac
  if [ "$hits" != "0" ]; then echo "PROBLEM  ${file#"$out"/}: $hits line(s) with a login name or a path of a machine"; problems=$((problems + 1)); fi
done < <(find "$out" -type f)

files="$(find "$out" -type f | wc -l)"
largest="$(find "$out" -type f -printf '%s %P\n' | sort -rn | head -1)"
echo "Folder: $out"
echo "Analyses: ${names[*]}"
echo "Files: $files; in all $(du -sk "$out" | cut -f1) kB; the largest: $largest"
if [ "$problems" -gt 0 ]; then echo "SERVER_FOLDER $problems problem(s): do not deploy this folder."; exit 1; fi
echo "SERVER_FOLDER ok: $looked_for"
