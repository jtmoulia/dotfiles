#!/usr/bin/env bash
# hub-health — probe the hub's loopback app services and print one line each.
# Read-only. Part of the host half of the super-deploy (see `hubops deploy`).
#
# Services are declared in the role defaults `hubdeploy_services`; this script
# carries its own copy so it works standalone on the host. Keep them in sync.
set -u

# name port path
SERVICES=(
  "briefing-server 8765 /"
  "artifact-merge  8768 /"
  "model-viewer    8769 /"
  "tools-container 8772 /api/health"
  "personal-org    8773 /"
)

rc=0
for entry in "${SERVICES[@]}"; do
  read -r name port path <<<"$entry"
  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 "http://127.0.0.1:${port}${path}" || echo 000)
  if [ "$code" = 200 ]; then
    printf '%-18s %-6s ok\n' "$name" "$code"
  else
    printf '%-18s %-6s DOWN\n' "$name" "$code"
    rc=1
  fi
done
exit $rc
