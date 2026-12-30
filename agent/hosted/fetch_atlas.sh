#!/usr/bin/env bash
# Fetch the published analyses that the hosted tool server serves.
#
#   agent/hosted/fetch_atlas.sh <list> <new folder>
#
# <list> is agent/hosted/atlas_sources.tsv: per file the analysis it belongs to, its place
# in the folder of the analysis, its SHA-256 and the public address it is fetched from.
# The new folder gets one folder per analysis, laid out like the report of a run
# (manifest.json, status.json, run_spec.yaml, tables/), which is what build_folder.sh takes.
#
# Every file is compared with the SHA-256 of the list, and the script ends with status 1 at
# the first one that differs or cannot be fetched: an image is never built from a file other
# than the one that was listed.
#
# FLARE_ATLAS_MIRROR: when set, the files are read from this folder and not from the
# network. It is a copy of the repository the addresses point into (the folder that holds
# data/), and is meant for checking the list on a machine that has such a copy. The
# checksums are compared in the same way.
set -euo pipefail
if [ $# -ne 2 ]; then sed -n 2,4p "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 2; fi
list="$1"; out="$2"
[ -f "$list" ] || { echo "$list: no such list."; exit 2; }
if [ -e "$out" ] && [ -n "$(ls -A "$out" 2>/dev/null)" ]; then echo "$out is not empty; give a new folder."; exit 2; fi
mkdir -p "$out"
out="$(cd "$out" && pwd)"
mirror="${FLARE_ATLAS_MIRROR:-}"

files=0
analyses=()
while IFS=$'\t' read -r analysis file sha url rest; do
  case "$analysis" in ''|'#'*|analysis) continue ;; esac
  [[ "$analysis" =~ ^[A-Za-z0-9][A-Za-z0-9._-]*$ ]] || { echo "Not a name of an analysis: $analysis"; exit 1; }
  [[ "$file" =~ ^(manifest\.json|status\.json|run_spec\.yaml|tables/[A-Za-z0-9][A-Za-z0-9._-]*)$ ]] \
    || { echo "$analysis: not a file of a report: $file"; exit 1; }
  [[ "$sha" =~ ^[0-9a-f]{64}$ ]] || { echo "$analysis/$file: not a SHA-256: $sha"; exit 1; }
  [[ "$url" =~ ^https://[A-Za-z0-9./_-]+$ ]] || { echo "$analysis/$file: not an https address: $url"; exit 1; }
  target="$out/$analysis/$file"
  mkdir -p "$(dirname "$target")"
  if [ -n "$mirror" ]; then
    case "$url" in
      */data/*) from="$mirror/data/${url#*/data/}" ;;
      *) echo "$analysis/$file: the address has no data/ part to look up in the copy: $url"; exit 1 ;;
    esac
    cp "$from" "$target" || { echo "$analysis/$file: not in the copy: $from"; exit 1; }
  else
    curl --fail --silent --show-error --location --retry 3 --max-time 300 --output "$target" "$url" \
      || { echo "$analysis/$file: could not be fetched from $url"; exit 1; }
  fi
  got="$(sha256sum "$target" | cut -d' ' -f1)"
  if [ "$got" != "$sha" ]; then
    echo "$analysis/$file: SHA-256 is $got, the list says $sha"
    exit 1
  fi
  files=$((files + 1))
  case " ${analyses[*]:-} " in *" $analysis "*) ;; *) analyses+=("$analysis") ;; esac
done < "$list"

[ "$files" -gt 0 ] || { echo "$list names no file."; exit 1; }
for analysis in "${analyses[@]}"; do
  for needed in manifest.json status.json run_spec.yaml tables; do
    [ -e "$out/$analysis/$needed" ] || { echo "$analysis: the list has no $needed."; exit 1; }
  done
done
if [ -n "$mirror" ]; then origin="a copy on this machine"; else origin="the network"; fi
echo "ATLAS ok: $files files of ${#analyses[@]} analyses (${analyses[*]}) from $origin, every SHA-256 as listed"
