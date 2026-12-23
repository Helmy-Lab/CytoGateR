#!/usr/bin/env bash
# Starts (or replaces) the CytoGateR container on this machine:
#   sudo bash run.sh [image]        # default image: cytogater
# The app answers on this machine only (127.0.0.1:3838), because it has no login of
# its own; reach it through a tunnel (docs/aws-vm.md). It restarts after a reboot.
# Put Bonsai's code in /opt/bonsai first if you want the Bonsai method.
set -euo pipefail
IMAGE="${1:-cytogater}"
args=(--detach --name cytogater --restart unless-stopped
      --publish 127.0.0.1:3838:3838 --shm-size 1g
      --log-opt max-size=10m --log-opt max-file=3)
if [[ -f /opt/bonsai/bonsai/bonsai_main.py ]]; then
  args+=(--volume /opt/bonsai:/opt/bonsai:ro)
fi
for v in CYTOGATER_WORKERS CYTOGATER_BONSAI_CORES; do
  if [[ -n "${!v:-}" ]]; then args+=(--env "$v"); fi
done
docker rm -f cytogater >/dev/null 2>&1 || true
docker run "${args[@]}" "$IMAGE"
echo "Started. Logs: sudo docker logs -f cytogater"
