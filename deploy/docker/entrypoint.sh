#!/usr/bin/env bash
# Starts CytoGateR in the container. Settings not given with `docker run -e` follow
# the machine: half the CPUs as background R workers (at least 2), up to 4 MPI
# processes per Bonsai run, and Bonsai on if its code is mounted at /opt/bonsai.
set -euo pipefail
cpus=$(nproc)
export CYTOGATER_WORKERS="${CYTOGATER_WORKERS:-$(( cpus / 2 > 2 ? cpus / 2 : 2 ))}"
export CYTOGATER_BONSAI_CORES="${CYTOGATER_BONSAI_CORES:-$(( cpus > 4 ? 4 : cpus ))}"
export CYTOGATER_BONSAI_CPUS="${CYTOGATER_BONSAI_CPUS:-$cpus}"
if [[ -z "${CYTOGATER_BONSAI_REPO:-}" && -f /opt/bonsai/bonsai/bonsai_main.py ]]; then
  export CYTOGATER_BONSAI_REPO=/opt/bonsai
fi
echo "CytoGateR: $cpus CPUs, $CYTOGATER_WORKERS workers, Bonsai: ${CYTOGATER_BONSAI_REPO:-off (no code at /opt/bonsai)}"
cd /opt/cytogater
exec Rscript -e "shiny::runApp('.', host = '0.0.0.0', port = 3838, launch.browser = FALSE)"
