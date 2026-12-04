#!/usr/bin/env bash
set -euo pipefail

action_dir=$(dirname "$0")
# Bound idle connections while allowing active downloads to finish.
options=(--no-install-recommends -o Acquire::http::Timeout=15 -o Acquire::https::Timeout=15)
if [ -n "$CACHE_KEY" ]; then
  cache="$RUNNER_TEMP/msan-apt"
  # A partial restore can include packages from a different install plan.
  # Prefetch missing archives with short idle timeouts.
  download_start=$SECONDS
  prefetch=$(PATH="$PATH:/usr/lib/apt" python3 "$action_dir/prune_archives.py" "$cache")
  read -r missing switch_mirrors <<< "$prefetch"
  options+=(-o "Dir::Cache::archives=$cache/archives" -o APT::Keep-Downloaded-Packages=true)
  if [ "$missing" -gt 0 ]; then
    download=(sudo apt-get --quiet -y --download-only -o Acquire::Retries=0 "${options[@]}" install $PACKAGES)
    if [ "$switch_mirrors" = true ] && bash .github/workflows/disable_azure_mirror.sh --defer-regional; then
      echo 'APT archive prefetch did not complete. Trying another mirror for the remaining archives.'
      # The download can overlap tool preparation. Only the install needs to wait.
      if [[ -n "${WARM_DIRECTORY:-}" && ! -s "$WARM_DIRECTORY/status" ]]; then
        timeout --kill-after=2s 15s "${download[@]}" || echo 'APT install will retry the alternate mirror.'
      fi
    else
      bash .github/workflows/disable_azure_mirror.sh --try-regional-download \
        --elapsed "$((SECONDS - download_start))" "${download[@]}"
    fi
  fi
fi
if [ -n "${WARM_DIRECTORY:-}" ]; then
  # Wait before dpkg can replace headers or libraries used by the compiler.
  bash "$action_dir/background_task.sh" --wait "$WARM_DIRECTORY"
  if [ ! -s "$WARM_DIRECTORY/status" ] || [ "$(cat "$WARM_DIRECTORY/status")" != 0 ]; then
    echo 'The test step will prepare its tool again'
  fi
fi
timeout 15m bash .github/workflows/retry.sh \
  sudo "NEEDRESTART_SUSPEND=$NEEDRESTART_SUSPEND" apt-get --quiet -y "${options[@]}" install $PACKAGES
