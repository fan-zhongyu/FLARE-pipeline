#!/usr/bin/env bash
# The checks of the plugin (agent/plugin), of the prompts, the resources and the read-only
# switch of the tool server, and of its HTTP entry (agent/hosted). No model is asked in any of
# them, and nothing leaves this machine.
#
#   tests/plugin/run_checks.sh <record folder> [--client <program>] [--atlas <dir>] [--published <pipeline>]
#                              [--site-copy <dir>]
#
#   <record folder>   a new folder; everything the checks print is kept there, one file or more
#                     per step, SUMMARY.txt says which steps passed, SHA256SUMS lists the files
#   --client          the command-line program of the client the plugin is made for. Without it
#                     the steps that need the client (8 to 12) are left out.
#   --atlas           published report bundles, so that the fits of an atlas are checked too
#   --published       a checkout of the published pipeline of the same version: the instruction
#                     text and the tool definitions are compared with it
#   --site-copy       a copy of the repository of the published website (the folder that holds
#                     data/): the recipe of the image takes the files of the atlas from it
#
# The environment of the pipeline has to be set (environment/README.md).
#
# Steps:
#    1  the instruction text and the tool definitions against the published pipeline
#    2  the unit tests (tests/unit/run.R)
#    3  the self-tests of flare-chat and of the benchmark runner (left out without Python 3.10)
#    4  the tool server spoken to line by line: all tools, the three that only read, and started
#       the way the plugin starts it (stdio_check.py; every line kept by serve_logged.py)
#    5  what a server that only reads needs: its tools, prompts and resources in an empty
#       environment, without FLARE, LD score regression, PLINK 2 or reference data
#       (read_only_needs.R)
#    6  the HTTP entry on 127.0.0.1 in front of the server that only reads (http_check.py)
#    7  the folder for a host that runs containers: put together by agent/hosted/build_folder.sh
#       from this pipeline and the atlas, looked through, and the server run from that folder
#       alone, in an empty environment and through its HTTP entry (left out without --atlas);
#       and the recipe by which a build service makes the image
#       (.github/workflows/hosted-image.yml): every step parses, and the steps before the
#       container is built are run word for word, with the files of the atlas read from a copy
#       of the published site and compared with their checksums (left out without --site-copy)
#    8  the client validates the plugin and the list of plugin sources at the top of the repository
#    9  the client installs the plugin from the repository, in a configuration folder of its own
#   10  the client loads the plugin for one session from its folder, without installing it
#   11  dry run: the client, with the plugin installed, talks to scripted_model_endpoint.py on
#       this machine in place of a model. Shows that the client starts the plugin's server, what
#       it asks the server for, and that the tools and the skill are offered. Made twice: as the
#       client is by default (it names the tools and loads their definitions when needed), and
#       with the definitions given at once, where the stand-in also asks for one call
#       (dryrun_read.py reads what was kept).
#   12  the settings of whoever runs this were not changed by steps 8 to 11
#
# The client is run with an empty home folder and an empty configuration folder in a temporary
# work area, and without any variable of the terminal that names a provider, a key or a session
# of the client. In step 11 the only address it is given is 127.0.0.1.
set -uo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
home="$(cd "$here/../.." && pwd)"
if [ $# -lt 1 ]; then sed -n 2,19p "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 2; fi
records="$1"; shift
client=""; atlas=""; published=""; site_copy=""
while [ $# -gt 0 ]; do
  case "$1" in
    --client) client="$2"; shift 2 ;;
    --atlas) atlas="$(cd "$2" && pwd)"; shift 2 ;;
    --published) published="$(cd "$2" && pwd)"; shift 2 ;;
    --site-copy) site_copy="$(cd "$2" && pwd)"; shift 2 ;;
    *) echo "Unknown option $1"; exit 2 ;;
  esac
done
if [ -e "$records" ] && [ -n "$(ls -A "$records" 2>/dev/null)" ]; then echo "$records is not empty; give a new folder."; exit 2; fi
[ -n "${FLARE_RUN_RSCRIPT:-}" ] || { echo "The environment of the pipeline is not set (FLARE_RUN_RSCRIPT)."; exit 2; }
mkdir -p "$records"
records="$(cd "$records" && pwd)"
work="$(mktemp -d "${TMPDIR:-/tmp}/flare-plugin-checks-XXXXXX")"
endpoint=""
trap '[ -n "$endpoint" ] && kill "$endpoint" 2>/dev/null; rm -rf "$work"' EXIT
python="${FLARE_CHECK_PYTHON:-python3}"
summary="$records/SUMMARY.txt"
failed=0

note() { echo "$*" | tee -a "$summary"; }
verdict() {   # verdict <step> <status> <what>
  if [ "$2" -eq 0 ]; then note "pass  $1  $3"; else note "FAIL  $1  $3"; failed=$((failed + 1)); fi
}
finish() {
  note ""
  note "$failed step(s) failed. Ended $(date '+%Y-%m-%d %H:%M:%S %Z'). Records: $records"
  (cd "$records" && sha256sum -- * > "$work/sums" 2>/dev/null; cp "$work/sums" SHA256SUMS)
  exit $((failed > 0))
}

{
  echo "run_checks.sh, started $(date '+%Y-%m-%d %H:%M:%S %Z') on $(hostname -s)"
  echo "pipeline: $home, version $(cat "$home/VERSION"), commit $(git -C "$home" rev-parse --short HEAD 2>/dev/null || echo none)$([ -n "$(git -C "$home" status --porcelain -- . ':(exclude)tests/plugin/records' ':(exclude)tests/plugin/RECORDS.md' 2>/dev/null)" ] && echo ' with changes not yet committed')"
  echo "client: ${client:-none}$([ -n "$client" ] && echo ", $("$client" --version 2>/dev/null | head -1)")"
  echo "atlas: ${atlas:-none}"
  echo "published pipeline: ${published:-none}$([ -n "$published" ] && echo ", commit $(git -C "$published" rev-parse --short HEAD 2>/dev/null)")"
  echo
} | tee "$summary"

# 1 ---------------------------------------------------------------------------------------------
(
  status=0
  echo "sha256 of tests/agent/instructions.md:"
  sha256sum "$home/tests/agent/instructions.md" | cut -d' ' -f1
  "$home/bin/flare-tools" list > "$records/01_tools_list.json"
  echo "sha256 of the output of flare-tools list:"
  sha256sum "$records/01_tools_list.json" | cut -d' ' -f1
  echo "sha256 of the tool definitions as flare-chat sends them (name, description, input_schema; keys sorted):"
  "$python" "$here/tools_checksum.py" "$records/01_tools_list.json"
  if [ -n "$published" ]; then
    "$published/bin/flare-tools" list > "$records/01_tools_list_published.json"
    if cmp "$home/tests/agent/instructions.md" "$published/tests/agent/instructions.md"; then
      echo "instructions: the same bytes as in the published pipeline"; else echo "instructions: DIFFERENT from the published pipeline"; status=1; fi
    if cmp "$records/01_tools_list.json" "$records/01_tools_list_published.json"; then
      echo "flare-tools list: the same bytes as the published pipeline prints"; else echo "flare-tools list: DIFFERENT from the published pipeline"; status=1; fi
  else
    echo "no published pipeline given: nothing compared"
  fi
  exit $status
) > "$records/01_identity.txt" 2>&1
verdict 1 $? "instruction text and tool definitions$([ -n "$published" ] && echo ' are those of the published pipeline' || echo ' (checksums only, nothing to compare with)')"

# 2 ---------------------------------------------------------------------------------------------
"$FLARE_RUN_RSCRIPT" --vanilla "$home/tests/unit/run.R" > "$records/02_unit_tests.txt" 2>&1
verdict 2 $? "unit tests: $(grep '^UNIT_TESTS' "$records/02_unit_tests.txt" | tail -1)"

# 3 ---------------------------------------------------------------------------------------------
agent_python="${FLARE_AGENT_PYTHON:-$python}"
if "$agent_python" -c 'import sys; sys.exit(0 if sys.version_info >= (3, 10) else 1)' 2>/dev/null; then
  ( "$agent_python" "$home/agent/flare_chat.py" --self-test; a=$?
    "$agent_python" "$home/tests/agent/run_cases.py" --self-test; b=$?
    exit $((a + b)) ) > "$records/03_self_tests.txt" 2>&1
  verdict 3 $? "self-tests of flare-chat and of the benchmark runner: $(tr '\n' ' ' < "$records/03_self_tests.txt" | cut -c1-160)"
else
  note "left out  3  self-tests of flare-chat and of the benchmark runner: no Python 3.10 (FLARE_AGENT_PYTHON)"
fi

# 4 ---------------------------------------------------------------------------------------------
stdio() {   # stdio <label> <options of stdio_check.py ...>
  local label="$1"; shift
  TMPDIR="$work" "$python" "$here/stdio_check.py" --home "$home" --out "$records/04_stdio_$label.json" \
    --wire "$records/04_stdio_${label}_wire.jsonl" --tools-list "$records/01_tools_list.json" \
    ${atlas:+--atlas "$atlas"} "$@" > "$records/04_stdio_$label.txt" 2>&1
  verdict 4 $? "tool server, $label: $(grep '^STDIO_CHECK' "$records/04_stdio_$label.txt" | tail -1)"
}
stdio all_tools
stdio read_only --read-only
stdio through_plugin --through-plugin

# 5 ---------------------------------------------------------------------------------------------
mkdir -p "$work/empty_home"
env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" "$FLARE_RUN_RSCRIPT" --vanilla \
  "$here/read_only_needs.R" "$home" ${atlas:+"$atlas"} > "$records/05_read_only_needs.txt" 2>&1
verdict 5 $? "a server that only reads, in an empty environment: $(grep '^READ_ONLY_NEEDS' "$records/05_read_only_needs.txt" | tail -1); packages:$(sed -n '/packages loaded by the end/,/^ok/p' "$records/05_read_only_needs.txt" | grep '^  ' | tr -s ' ' | tr '\n' ',' | sed 's/,$//')"

# 6 ---------------------------------------------------------------------------------------------
TMPDIR="$work" timeout 600 "$python" "$here/http_check.py" --home "$home" --out "$records/06_http.json" \
  --log "$records/06_http_gateway.log" ${atlas:+--atlas "$atlas"} > "$records/06_http.txt" 2>&1
verdict 6 $? "HTTP entry on 127.0.0.1: $(grep '^HTTP_CHECK' "$records/06_http.txt" | tail -1)"

# 7 ---------------------------------------------------------------------------------------------
# The check that the Dockerfile of a folder runs at the end of a build, taken from the
# Dockerfile and run with the R of this machine: with the atlas of the folder it must pass,
# with an empty atlas it must fail.
dockerfile_check() {   # dockerfile_check <folder>
  local folder="$1" build_check
  echo "the check that the Dockerfile runs at the end of a build, taken from the Dockerfile and run"
  echo "here with the R of this machine (the two paths of the image replaced by folders of this run):"
  build_check="$(awk '/^RUN echo /{on=1} on{print} on && !/\\$/{exit}' "$folder/Dockerfile" \
    | sed -e 's/^RUN //' -e 's/\\$//' | tr '\n' ' ' \
    | sed -e "s#/srv/flare/atlas#$folder/atlas#" -e "s#/tmp/flare-build-check#$work/flare-build-check#")"
  echo "  $build_check"
  mkdir -p "$work/empty_atlas"
  run_build_check() {
    (cd "$folder" && env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" \
       FLARE_RUN_RSCRIPT="$FLARE_RUN_RSCRIPT" sh -c "$1")
  }
  if [ -z "$build_check" ]; then
    echo "BUILD_CHECK missing: the Dockerfile has no such check"; return 1
  elif ! run_build_check "$build_check"; then
    echo "BUILD_CHECK failed with the atlas of the folder"; return 1
  elif run_build_check "${build_check//$folder\/atlas/$work/empty_atlas}"; then
    echo "BUILD_CHECK passed with an empty atlas, which it must not"; return 1
  fi
  echo "BUILD_CHECK passes with the atlas of the folder and fails with an empty atlas"
}

# The folder a host that runs containers builds the server from. It is put together here from
# this pipeline and the atlas, and the server is then run from that folder alone.
if [ -n "$atlas" ]; then
  pairs=()
  for manifest in "$atlas"/*/manifest.json; do
    [ -f "$manifest" ] && pairs+=("$(basename "$(dirname "$manifest")")=$(dirname "$manifest")")
  done
  (
    status=0
    echo "\$ agent/hosted/build_folder.sh <new folder> ${pairs[*]%%=*}"
    "$home/agent/hosted/build_folder.sh" "$work/server_folder" "${pairs[@]}" || status=1
    echo
    echo "what the Dockerfile copies and starts is in the folder:"
    for needed in Dockerfile README.md CONTENTS.txt atlas pipeline/bin/flare-tools pipeline/agent/hosted/gateway.py; do
      if [ -e "$work/server_folder/$needed" ]; then echo "  there    $needed"; else echo "  MISSING  $needed"; status=1; fi
    done
    echo
    dockerfile_check "$work/server_folder" || status=1
    echo
    echo "the server that only reads, run from the folder alone in an empty environment:"
    env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" "$FLARE_RUN_RSCRIPT" --vanilla \
      "$here/read_only_needs.R" "$work/server_folder/pipeline" "$work/server_folder/atlas" || status=1
    echo
    echo "the HTTP entry of the folder on 127.0.0.1, with the server command of the Dockerfile:"
    env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" FLARE_RUN_RSCRIPT="$FLARE_RUN_RSCRIPT" \
      timeout 600 "$python" "$here/http_check.py" --home "$work/server_folder/pipeline" --atlas "$work/server_folder/atlas" \
      --out "$records/07_server_folder_http.json" --log "$records/07_server_folder_gateway.log" || status=1
    exit $status
  ) > "$records/07_server_folder.txt" 2>&1
  folder_status=$?
  [ -f "$work/server_folder/CONTENTS.txt" ] && cp "$work/server_folder/CONTENTS.txt" "$records/07_server_folder_contents.txt"
  verdict 7 $folder_status "the folder for a container host: $(grep '^SERVER_FOLDER' "$records/07_server_folder.txt" | tail -1); $(grep '^BUILD_CHECK' "$records/07_server_folder.txt" | tail -1); $(grep '^READ_ONLY_NEEDS' "$records/07_server_folder.txt" | tail -1); $(grep '^HTTP_CHECK' "$records/07_server_folder.txt" | tail -1)"
else
  note "left out  7  the folder for a container host: no atlas given (--atlas)"
fi

# The recipe by which a build service makes the image. What needs a container program (the
# build, the start of a container, the publication) cannot be run here; what comes before it
# is run word for word, and the folder it ends in is checked like the folder above.
if [ -n "$site_copy" ]; then
  (
    status=0
    mkdir -p "$work/recipe/run" "$work/recipe/temp" "$work/empty_home"
    echo "the steps of .github/workflows/hosted-image.yml:"
    "$FLARE_RUN_RSCRIPT" --vanilla "$here/recipe_steps.R" "$home/.github/workflows/hosted-image.yml" "$work/recipe/steps" || status=1
    echo
    echo "every step parses as a script:"
    for step in "$work"/recipe/steps/*.sh; do
      if bash -n "$step"; then echo "  parses   $(head -1 "$step" | sed 's/^# //')"; else echo "  FAILED   $(head -1 "$step" | sed 's/^# //')"; status=1; fi
    done
    echo
    echo "steps 2 and 3, run word for word (the files of the atlas are read from the copy of the"
    echo "published site at $site_copy and compared with their checksums):"
    ln -s "$home" "$work/recipe/run/src"
    for number in 02 03; do
      step="$work/recipe/steps/${number}_step.sh"
      echo "--- $(head -1 "$step" | sed 's/^# //')"
      (cd "$work/recipe/run" && env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" \
         RUNNER_TEMP="$work/recipe/temp" GITHUB_REPOSITORY=owner/repository \
         GITHUB_SHA=0000000000000000000000000000000000000000 FLARE_ATLAS_MIRROR="$site_copy" \
         bash --noprofile --norc -eo pipefail "$step") || status=1
    done
    echo
    dockerfile_check "$work/recipe/temp/server" || status=1
    echo
    echo "the server that only reads, run from that folder alone in an empty environment:"
    env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" "$FLARE_RUN_RSCRIPT" --vanilla \
      "$here/read_only_needs.R" "$work/recipe/temp/server/pipeline" "$work/recipe/temp/server/atlas" || status=1
    echo
    echo "the HTTP entry of that folder on 127.0.0.1, with the server command of the Dockerfile:"
    env -i PATH=/usr/bin:/bin HOME="$work/empty_home" TMPDIR="$work" FLARE_RUN_RSCRIPT="$FLARE_RUN_RSCRIPT" \
      timeout 600 "$python" "$here/http_check.py" --home "$work/recipe/temp/server/pipeline" --atlas "$work/recipe/temp/server/atlas" \
      --out "$records/07_recipe_http.json" --log "$records/07_recipe_gateway.log" || status=1
    exit $status
  ) > "$records/07_recipe.txt" 2>&1
  recipe_status=$?
  [ -f "$work/recipe/temp/server/CONTENTS.txt" ] && cp "$work/recipe/temp/server/CONTENTS.txt" "$records/07_recipe_contents.txt"
  verdict 7 $recipe_status "the recipe of the image: $(grep '^RECIPE_STEPS' "$records/07_recipe.txt" | tail -1); $(grep -c '^  parses ' "$records/07_recipe.txt") parse; $(grep '^ATLAS' "$records/07_recipe.txt" | tail -1); $(grep '^SERVER_FOLDER' "$records/07_recipe.txt" | tail -1); $(grep '^BUILD_CHECK' "$records/07_recipe.txt" | tail -1); $(grep '^READ_ONLY_NEEDS' "$records/07_recipe.txt" | tail -1); $(grep '^HTTP_CHECK' "$records/07_recipe.txt" | tail -1)"
else
  note "left out  7  the recipe of the image: no copy of the published site given (--site-copy)"
fi

if [ -z "$client" ]; then
  note "left out  8 to 12  no client program given (--client)"
  finish
fi

# The client, kept away from the settings of whoever runs this ----------------------------------
own_home="$(cd ~ && pwd)"
before="$work/own_settings_before.txt"
own_settings() {
  for f in "$own_home/.claude/settings.json" "$own_home/.claude/plugins/installed_plugins.json" \
           "$own_home/.claude/plugins/known_marketplaces.json"; do
    if [ -f "$f" ]; then echo "$(sha256sum "$f" | cut -d' ' -f1)  ~${f#"$own_home"}"; else echo "not there  ~${f#"$own_home"}"; fi
  done
}
own_settings > "$before"
mkdir -p "$work/client_home" "$work/client_config" "$work/project"
clean=()
while IFS= read -r name; do clean+=(-u "$name"); done \
  < <(env | cut -d= -f1 | grep -E '^(CLAUDE|ANTHROPIC|MCP_|DISABLE_|ENABLE_)' || true)
extra=()
run_client() {   # run_client <seconds> <arguments of the client ...>; further settings in the array `extra`
  local limit="$1"; shift
  (cd "$work/project" && env "${clean[@]}" HOME="$work/client_home" CLAUDE_CONFIG_DIR="$work/client_config" \
     CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1 "${extra[@]}" timeout "$limit" "$client" "$@")
}
step() {   # step <file> <seconds> <arguments ...>: run, keep the output with the command, return its status
  local file="$1"; shift
  { echo "\$ client ${*:2}"; run_client "$@"; local s=$?; echo "[exit status $s]"; echo; return $s; } >> "$records/$file" 2>&1
}

# 8 ---------------------------------------------------------------------------------------------
step 08_validate.txt 120 plugin validate "$home/agent/plugin" --strict; a=$?
step 08_validate.txt 120 plugin validate "$home" --strict; b=$?
run_client 120 plugin validate "$home/agent/plugin" --json > "$records/08_validate_plugin.json" 2>/dev/null
run_client 120 plugin validate "$home" --json > "$records/08_validate_sources.json" 2>/dev/null
verdict 8 $((a + b)) "the client validates the plugin and the list of plugin sources, warnings counted as errors"

# 9 ---------------------------------------------------------------------------------------------
step 09_install.txt 120 plugin marketplace add "$home"; a=$?
step 09_install.txt 120 plugin marketplace list
step 09_install.txt 120 plugin install flare@flare-pipeline; b=$?
step 09_install.txt 120 plugin list
step 09_install.txt 120 plugin details flare; c=$?
run_client 120 plugin list --json > "$records/09_plugin_list.json" 2>/dev/null
extra=(FLARE_PIPELINE_HOME="$home")
step 09_install.txt 120 mcp list
extra=()
grep -q 'flare@flare-pipeline' "$records/09_plugin_list.json"; d=$?
verdict 9 $((a + b + c + d)) "the client installs the plugin from the repository and lists it with one skill and one tool server"

# 10 --------------------------------------------------------------------------------------------
mkdir -p "$work/client_config_bare"
{ echo "\$ client --plugin-dir <plugin folder> plugin list   (in a second, empty configuration folder)"
  (cd "$work/project" && env "${clean[@]}" HOME="$work/client_home" CLAUDE_CONFIG_DIR="$work/client_config_bare" \
     CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1 timeout 120 "$client" --plugin-dir "$home/agent/plugin" plugin list)
  s=$?; echo "[exit status $s]"; } > "$records/10_one_session.txt" 2>&1
grep -q 'flare@inline' "$records/10_one_session.txt"
verdict 10 $? "the client loads the plugin for one session from its folder"

# 11 --------------------------------------------------------------------------------------------
# The plugin starts $FLARE_PIPELINE_HOME/bin/flare-tools. Here that is a stand-in which starts the
# real program behind serve_logged.py, so that every line between client and server is kept.
mkdir -p "$work/logged_pipeline/bin"
{ echo '#!/usr/bin/env bash'
  echo "exec \"$python\" \"$here/serve_logged.py\" \"\$FLARE_CHECK_WIRE_LOG\" \"$home/bin/flare-tools\" \"\$@\""
} > "$work/logged_pipeline/bin/flare-tools"
chmod +x "$work/logged_pipeline/bin/flare-tools"
dryrun() {   # dryrun <label> <what is expected: deferred | upfront> [setting of the client ...]
  local label="$1" expected="$2"; shift 2
  local pre="$records/11_dryrun_$label"
  local port
  port="$("$python" -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')"
  "$python" "$here/scripted_model_endpoint.py" "$port" "${pre}_endpoint.jsonl" \
    "Run FLARE and read its results with the tools of the FLARE pipeline" "${pre}_requests_full.jsonl" &
  endpoint=$!
  sleep 1
  extra=(ANTHROPIC_BASE_URL="http://127.0.0.1:$port" ANTHROPIC_API_KEY=dry-run FLARE_PIPELINE_HOME="$work/logged_pipeline"
         FLARE_CHECK_WIRE_LOG="${pre}_wire.jsonl" ${atlas:+FLARE_TOOLS_ATLAS="$atlas"} "$@")
  { echo "\$ client -p <one line> --allowedTools <list_fits of the plugin's server> ...   settings of the client: ${*:-none}"
    echo "the address of the model is http://127.0.0.1:$port (scripted_model_endpoint.py on this machine)"
    run_client 120 -p "Dry run: which fits can be read?" --model claude-sonnet-5-5 \
      --allowedTools mcp__plugin_flare_flare__list_fits --output-format stream-json --verbose --max-budget-usd 1 \
      < /dev/null > "${pre}_stream.jsonl" 2> "${pre}_stderr.txt"
    echo "[exit status $?]"; } > "$pre.txt" 2>&1
  kill "$endpoint" 2>/dev/null; wait "$endpoint" 2>/dev/null; endpoint=""
  extra=()
  "$python" "$here/dryrun_read.py" "$pre" "$expected" >> "$pre.txt" 2>&1
  verdict 11 $? "dry run of the client with the plugin against the stand-in for a model, $label: $(grep '^DRYRUN_CHECK' "$pre.txt" | tail -1)"
}
dryrun default deferred
dryrun tools_upfront upfront ENABLE_TOOL_SEARCH=false

# 12 --------------------------------------------------------------------------------------------
{ echo "before:"; cat "$before"; echo "after:"; own_settings
  echo "files the client left in its own configuration folder:"; (cd "$work/client_config" && find . -type f | sort | head -80)
  echo "files the client left in its own home folder:"; (cd "$work/client_home" && find . -type f | sort | head -40)
  own_settings | cmp -s - "$before"; } > "$records/12_own_settings.txt" 2>&1
verdict 12 $? "the settings of whoever runs this are as before"

finish
