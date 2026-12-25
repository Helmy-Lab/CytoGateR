#!/usr/bin/env bash
# Sets up CytoGateR on a fresh Ubuntu 24.04 (x86_64) cloud VM, such as an AWS EC2
# instance. See docs/aws-vm.md for choosing the VM and connecting to it.
#
# Run once, on the VM, as a user with sudo (on EC2 Ubuntu images: "ubuntu"):
#   curl -fsSLO https://raw.githubusercontent.com/Helmy-Lab/CytoGateR/main/deploy/aws/setup_vm.sh
#   sudo bash setup_vm.sh                 # app from the main branch
#   sudo BRANCH=pr-1 bash setup_vm.sh     # or another branch
#
# Optional: copy the Bonsai code (Zenodo, https://doi.org/10.5281/zenodo.20370956)
# to /opt/bonsai before running, or later, then run this script again; it skips
# what is already done.
#
# What it does:
#   1. R from CRAN, with R packages as prebuilt Ubuntu binaries (r2u): about
#      10 minutes instead of an hour or more of compiling
#   2. The app in /opt/cytogater, run by a "cytogater" system user
#   3. Bonsai's Python environment with Open MPI, if /opt/bonsai exists
#   4. A systemd service that starts the app at boot on 127.0.0.1:3838 only;
#      you reach it through an SSH tunnel, so no web port is open to the internet

set -euo pipefail

REPO_URL="${REPO_URL:-https://github.com/Helmy-Lab/CytoGateR.git}"
BRANCH="${BRANCH:-main}"
APP_DIR=/opt/cytogater
BONSAI_DIR=/opt/bonsai
BONSAI_ENV=/opt/bonsai-env
APP_USER=cytogater
PORT=3838

if [[ $EUID -ne 0 ]]; then echo "Run with sudo: sudo bash $0" >&2; exit 1; fi
. /etc/os-release
if [[ "${VERSION_CODENAME:-}" != "noble" || "$(dpkg --print-architecture)" != "amd64" ]]; then
  echo "This script is for Ubuntu 24.04 (noble) on x86_64 (amd64)." >&2
  echo "Found: ${PRETTY_NAME:-unknown} on $(dpkg --print-architecture)." >&2
  exit 1
fi
export DEBIAN_FRONTEND=noninteractive

echo "== 1/4 R and system libraries"
apt-get update
apt-get install -y --no-install-recommends ca-certificates wget gnupg git \
  build-essential gfortran cmake pkg-config \
  libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev libharfbuzz-dev \
  libfribidi-dev libfreetype6-dev libpng-dev libtiff5-dev libjpeg-dev libglpk-dev \
  libgsl-dev libhdf5-dev libudunits2-dev pandoc \
  python3-venv python3-dev python3-dbus python3-gi python3-apt \
  openmpi-bin libopenmpi-dev

# CRAN's R for Ubuntu, and r2u: every CRAN and Bioconductor package as an apt
# binary, used automatically by install.packages() through bspm.
if [[ ! -f /etc/apt/sources.list.d/cranapt.list ]]; then
  wget -q -O /etc/apt/trusted.gpg.d/cran_ubuntu_key.asc \
    https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc
  echo "deb [arch=amd64] https://cloud.r-project.org/bin/linux/ubuntu noble-cran40/" \
    > /etc/apt/sources.list.d/cran_r.list
  wget -q -O /etc/apt/trusted.gpg.d/cranapt_key.asc \
    https://eddelbuettel.github.io/r2u/assets/dirk_eddelbuettel_key.asc
  echo "deb [arch=amd64] https://r2u.stat.illinois.edu/ubuntu noble main" \
    > /etc/apt/sources.list.d/cranapt.list
  cat > /etc/apt/preferences.d/99cranapt <<'EOF'
Package: *
Pin: release o=CRAN-Apt Project
Pin: release l=CRAN-Apt Packages
Pin-Priority: 700
EOF
  apt-get update
fi
apt-get install -y --no-install-recommends r-base-core r-base-dev r-cran-bspm
if ! grep -q "bspm::enable" /etc/R/Rprofile.site; then
  echo 'suppressMessages(bspm::enable()); options(bspm.version.check = FALSE)' >> /etc/R/Rprofile.site
fi

echo "== 2/4 CytoGateR in $APP_DIR (branch $BRANCH)"
id -u "$APP_USER" >/dev/null 2>&1 || useradd --system --create-home --shell /usr/sbin/nologin "$APP_USER"
if [[ -d "$APP_DIR/.git" ]]; then
  # Run git as the app's user: git refuses to work, even as root, in a repository
  # another user owns ("dubious ownership"). chown first, in case an earlier run
  # stopped before the chown below.
  chown -R "$APP_USER:$APP_USER" "$APP_DIR"
  app_git() { runuser -u "$APP_USER" -- env HOME="/home/$APP_USER" git -C "$APP_DIR" "$@"; }
  app_git fetch origin "$BRANCH"
  app_git checkout "$BRANCH"
  app_git pull --ff-only origin "$BRANCH"
else
  git clone --branch "$BRANCH" "$REPO_URL" "$APP_DIR"
fi
chown -R "$APP_USER:$APP_USER" "$APP_DIR"
# Installs into the system library (as root, so bspm can use apt binaries).
(cd "$APP_DIR" && Rscript install_packages.R)

echo "== 3/4 Bonsai (optional)"
if [[ -f "$BONSAI_DIR/bonsai/bonsai_main.py" ]]; then
  if [[ ! -x "$BONSAI_ENV/bin/python" ]]; then
    python3 -m venv "$BONSAI_ENV"
    "$BONSAI_ENV/bin/pip" install --upgrade pip
    "$BONSAI_ENV/bin/pip" install -r "$BONSAI_DIR/requirements.txt" mpi4py==4.0.0
  fi
  # Bonsai creates a "data" folder next to its code.
  install -d -o "$APP_USER" -g "$APP_USER" "$(dirname "$BONSAI_DIR")/data"
  BONSAI_FOUND=1
else
  echo "No $BONSAI_DIR/bonsai/bonsai_main.py: skipping Bonsai. The other four methods work."
  BONSAI_FOUND=0
fi

echo "== 4/4 Settings and service"
VCPUS=$(nproc)
# Background R workers: half the vCPUs (each Bonsai run starts up to 4 more
# MPI processes), at least 2.
WORKERS=$(( VCPUS / 2 > 2 ? VCPUS / 2 : 2 ))
BONSAI_CORES=$(( VCPUS >= 4 ? 4 : VCPUS ))
RENVIRON="/home/$APP_USER/.Renviron"
{
  echo "# Written by deploy/aws/setup_vm.sh; edit and run: sudo systemctl restart cytogater"
  echo "CYTOGATER_WORKERS=$WORKERS"
  if [[ $BONSAI_FOUND == 1 ]]; then
    echo "CYTOGATER_BONSAI_REPO=$BONSAI_DIR"
    echo "CYTOGATER_BONSAI_PYTHON=$BONSAI_ENV/bin/python"
    echo "CYTOGATER_BONSAI_CORES=$BONSAI_CORES"
  fi
} > "$RENVIRON"
chown "$APP_USER:$APP_USER" "$RENVIRON"

cat > /etc/systemd/system/cytogater.service <<EOF
[Unit]
Description=CytoGateR Shiny app
After=network-online.target
Wants=network-online.target

[Service]
User=$APP_USER
WorkingDirectory=$APP_DIR
Environment=R_ENVIRON_USER=$RENVIRON
ExecStart=/usr/bin/Rscript -e "shiny::runApp('$APP_DIR', host = '127.0.0.1', port = $PORT, launch.browser = FALSE)"
Restart=on-failure
RestartSec=5

[Install]
WantedBy=multi-user.target
EOF
systemctl daemon-reload
systemctl enable cytogater
systemctl restart cytogater

echo
echo "Done. CytoGateR is starting on 127.0.0.1:$PORT (workers: $WORKERS, Bonsai: $([[ $BONSAI_FOUND == 1 ]] && echo "on, $BONSAI_CORES MPI processes" || echo off))."
echo "Logs:   journalctl -u cytogater -f"
echo "Open it from your computer through an SSH tunnel (docs/aws-vm.md):"
echo "  ssh -i <key.pem> -L $PORT:127.0.0.1:$PORT ubuntu@<VM public address>"
echo "  then browse to http://localhost:$PORT"
