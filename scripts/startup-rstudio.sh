#!/bin/bash
set -euo pipefail

# Bakoverkompatibel wrapper som kaller det felles oppstartsskriptet startup.sh
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if [ -f "$SCRIPT_DIR/startup.sh" ]; then
  exec bash "$SCRIPT_DIR/startup.sh" "$@"
else
  # Når Dapla Lab (onyxia-init.sh) laster ned kun denne filen til /tmp,
  # henter vi startup.sh fra samme repo på GitHub.
  SCRIPT_REPO=$(echo "${PERSONAL_INIT_SCRIPT:-ssb-fellesr/scripts/startup.sh}" | cut -d'/' -f1)
  STARTUP_URL="https://raw.githubusercontent.com/statisticsnorway/${SCRIPT_REPO}/main/scripts/startup.sh"
  TMP_STARTUP="$(mktemp)"
  trap 'rm -f "$TMP_STARTUP"' EXIT

  if [ -n "${GIT_PERSONAL_ACCESS_TOKEN:-}" ]; then
    curl -fsSL -H "Authorization: Bearer $GIT_PERSONAL_ACCESS_TOKEN" "$STARTUP_URL" -o "$TMP_STARTUP"
  else
    curl -fsSL "$STARTUP_URL" -o "$TMP_STARTUP"
  fi

  bash "$TMP_STARTUP" "$@"
fi
