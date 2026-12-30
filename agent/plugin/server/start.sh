#!/usr/bin/env bash
# Start the tools of a FLARE pipeline installed on this machine as a local
# tool server (flare-tools serve), for a client that loaded this plugin.
#
#   start.sh [<project folder>]
#
# Settings are read from the environment the client was started in:
#   FLARE_PIPELINE_HOME      the folder of the pipeline, the one that holds
#                            bin/flare-tools. Without it, flare-tools is
#                            looked for on PATH.
#   FLARE_PIPELINE_SETTINGS  a file of settings that is read first, for
#                            example a filled-in copy of the pipeline's
#                            environment/example.sh (optional)
#   FLARE_TOOLS_SESSION      the session folder. Default: flare-session in
#                            the project folder, or in the current folder
#                            when no project folder was given.
#   FLARE_TOOLS_LONG_TASKS   wait, background or script (default: as
#                            flare-tools, which waits)
# and those flare-tools reads itself: FLARE_TOOLS_ATLAS, FLARE_RUN_REFERENCE,
# FLARE_TOOLS_CATALOGUE, FLARE_TOOLS_READ_ONLY and the FLARE_RUN_ settings.
#
# Standard output belongs to the protocol, so everything said here goes to
# standard error.
set -euo pipefail
project="${1:-$PWD}"

if [ -n "${FLARE_PIPELINE_SETTINGS:-}" ]; then
  if [ ! -r "$FLARE_PIPELINE_SETTINGS" ]; then
    echo "flare: the settings file $FLARE_PIPELINE_SETTINGS (FLARE_PIPELINE_SETTINGS) cannot be read." >&2
    exit 1
  fi
  # shellcheck disable=SC1090
  . "$FLARE_PIPELINE_SETTINGS" 1>&2
fi

if [ -n "${FLARE_PIPELINE_HOME:-}" ]; then
  tools="$FLARE_PIPELINE_HOME/bin/flare-tools"
else
  tools="$(command -v flare-tools || true)"
fi
if [ -z "$tools" ] || [ ! -x "$tools" ]; then
  {
    echo "flare: the FLARE pipeline was not found, so its tools cannot be started."
    echo "flare: install the pipeline (https://github.com/fan-zhongyu/FLARE-pipeline) and set"
    echo "flare: FLARE_PIPELINE_HOME to its folder in the environment this program is started from."
  } >&2
  exit 1
fi

options=(serve --session "${FLARE_TOOLS_SESSION:-$project/flare-session}")
if [ -n "${FLARE_TOOLS_LONG_TASKS:-}" ]; then
  options+=(--long-tasks "$FLARE_TOOLS_LONG_TASKS")
fi
exec "$tools" "${options[@]}"
