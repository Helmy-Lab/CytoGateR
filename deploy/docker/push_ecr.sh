#!/usr/bin/env bash
# Pushes the local "cytogater" image to the lab's ECR repository under a new version:
#   docker build -t cytogater .
#   bash deploy/docker/push_ecr.sh 0.2.0
# Versions are semantic (MAJOR.MINOR.PATCH) and never reused. Then install it on the
# machine with: bash deploy/aws/cytogater.sh update 0.2.0
set -euo pipefail
export PATH="$HOME/.local/bin:$PATH" AWS_PAGER="" AWS_REGION=ca-central-1
VERSION="${1:-}"
[[ "$VERSION" =~ ^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$ ]] ||
  { echo "Usage: bash $0 MAJOR.MINOR.PATCH   (for example 0.2.0)" >&2; exit 1; }

# In WSL without Docker's Linux socket, use Docker Desktop's Windows program.
DOCKER=docker
docker info >/dev/null 2>&1 || DOCKER=docker.exe
"$DOCKER" image inspect cytogater:latest >/dev/null 2>&1 ||
  { echo "No local image. Is Docker running? Then: docker build -t cytogater ." >&2; exit 1; }

ACCOUNT=$(aws sts get-caller-identity --query Account --output text)
REGISTRY="$ACCOUNT.dkr.ecr.$AWS_REGION.amazonaws.com"
TAGS=$(aws ecr list-images --repository-name cytogater --filter tagStatus=TAGGED \
  --query 'imageIds[].imageTag' --output text | tr '\t' '\n')
if grep -qxF "$VERSION" <<<"$TAGS"; then
  echo "Version $VERSION is already in ECR. Newest: $(sort -V <<<"$TAGS" | tail -1). Choose a higher one." >&2
  exit 1
fi

# Sign in with a throwaway settings folder: ECR's password is too long for Windows'
# credential store ("The stub received bad data"), and this way none is left behind.
if [[ "$DOCKER" == docker.exe ]]; then
  CONFIG=$(mktemp -d "$(wslpath "$(cmd.exe /c 'echo %TEMP%' 2>/dev/null | tr -d '\r')")/ecr.XXXXXX")
  CONFIG_ARG=$(wslpath -w "$CONFIG")
else
  CONFIG=$(mktemp -d); CONFIG_ARG=$CONFIG
fi
trap 'rm -rf "$CONFIG"' EXIT
echo "{\"auths\":{\"$REGISTRY\":{}}}" > "$CONFIG/config.json"
aws ecr get-login-password |
  "$DOCKER" --config "$CONFIG_ARG" login --username AWS --password-stdin "$REGISTRY" 2>/dev/null

"$DOCKER" tag cytogater:latest "$REGISTRY/cytogater:$VERSION"
"$DOCKER" --config "$CONFIG_ARG" push "$REGISTRY/cytogater:$VERSION"
echo "Pushed. Install it with: bash deploy/aws/cytogater.sh update $VERSION"
