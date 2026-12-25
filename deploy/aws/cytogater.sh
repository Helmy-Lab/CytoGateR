#!/usr/bin/env bash
# Runs the CytoGateR machine on AWS from your own computer (WSL, Linux or macOS):
#   bash cytogater.sh start    # turn the machine on
#   bash cytogater.sh open     # connect; then browse to http://localhost:3838
#   bash cytogater.sh stop     # turn it off, so it stops costing money per hour
#   bash cytogater.sh status
#   bash cytogater.sh update 0.2.0   # install that version from ECR (push it first:
#                                    # deploy/docker/push_ecr.sh); an older one rolls back
# Sign in first: aws sso login. "open" works from anywhere and needs AWS's
# session-manager-plugin (docs/aws-vm.md).
set -euo pipefail
export PATH="$HOME/.local/bin:$PATH" AWS_PAGER="" AWS_REGION=ca-central-1

find_machine() {
  read -r ID STATE < <(aws ec2 describe-instances \
    --filters Name=tag:Name,Values=cytogater Name=instance-state-name,Values=pending,running,stopping,stopped \
    --query 'Reservations[].Instances[].[InstanceId,State.Name]' --output text) || true
  [[ -n "${ID:-}" ]] || { echo "No CytoGateR machine found. Signed in? (aws sso login)" >&2; exit 1; }
}

find_machine
case "${1:-status}" in
  start)
    aws ec2 start-instances --instance-ids "$ID" >/dev/null
    aws ec2 wait instance-running --instance-ids "$ID"
    echo "Machine is on. The app needs about a minute more; then: bash $0 open" ;;
  stop)
    aws ec2 stop-instances --instance-ids "$ID" >/dev/null
    aws ec2 wait instance-stopped --instance-ids "$ID"
    echo "Machine is off." ;;
  open)
    [[ "$STATE" == running ]] || { echo "The machine is $STATE. First: bash $0 start" >&2; exit 1; }
    command -v session-manager-plugin >/dev/null || { echo "Install session-manager-plugin first (docs/aws-vm.md)." >&2; exit 1; }
    echo "Browse to http://localhost:3838 and keep this window open. Ctrl+C disconnects."
    aws ssm start-session --target "$ID" --document-name AWS-StartPortForwardingSession \
      --parameters '{"portNumber":["3838"],"localPortNumber":["3838"]}' ;;
  update)
    VERSION="${2:-}"
    [[ "$VERSION" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || { echo "Usage: bash $0 update MAJOR.MINOR.PATCH" >&2; exit 1; }
    [[ "$STATE" == running ]] || { echo "The machine is $STATE. First: bash $0 start" >&2; exit 1; }
    ACCOUNT=$(aws sts get-caller-identity --query Account --output text)
    REGISTRY="$ACCOUNT.dkr.ecr.$AWS_REGION.amazonaws.com"
    RUN_SH=$(base64 -w0 "$(dirname "$0")/../docker/run.sh")
    # Runs on the machine. The old app keeps running unless the download succeeds.
    SCRIPT="set -eo pipefail
      trap 'docker logout $REGISTRY >/dev/null 2>&1 || true' EXIT
      aws ecr get-login-password --region $AWS_REGION | docker login --username AWS --password-stdin $REGISTRY 2>/dev/null
      docker pull -q $REGISTRY/cytogater:$VERSION
      mkdir -p /opt/cytogater; echo $RUN_SH | base64 -d > /opt/cytogater/run.sh
      # The machine's firewall group admits only the load balancer to port 3838.
      CYTOGATER_BIND=0.0.0.0 bash /opt/cytogater/run.sh $REGISTRY/cytogater:$VERSION
      for i in \$(seq 60); do curl -fs -o /dev/null http://127.0.0.1:3838/ && { echo 'The app answers.'; exit 0; }; sleep 2; done
      echo 'The app did not answer within 2 minutes.' >&2; exit 1"
    CMD=$(aws ssm send-command --instance-ids "$ID" --document-name AWS-RunShellScript \
      --parameters "{\"commands\":[\"echo $(base64 -w0 <<<"$SCRIPT") | base64 -d | bash\"]}" \
      --query Command.CommandId --output text)
    echo "Installing $VERSION. This takes a few minutes..."
    while :; do
      sleep 5
      STATUS=$(aws ssm get-command-invocation --command-id "$CMD" --instance-id "$ID" --query Status --output text)
      case "$STATUS" in Pending|InProgress|Delayed) ;; *) break ;; esac
    done
    aws ssm get-command-invocation --command-id "$CMD" --instance-id "$ID" \
      --query '[StandardOutputContent,StandardErrorContent]' --output text
    [[ "$STATUS" == Success ]] || { echo "Update failed ($STATUS)." >&2; exit 1; }
    echo "Version $VERSION is running." ;;
  status)
    echo "$ID is $STATE"
    TG=$(aws elbv2 describe-target-groups --names cytogater-web --query 'TargetGroups[0].TargetGroupArn' --output text)
    HEALTH=$(aws elbv2 describe-target-health --target-group-arn "$TG" --targets "Id=$ID,Port=3838" \
      --query 'TargetHealthDescriptions[0].TargetHealth.[State,Description]' --output text)
    echo "Load balancer sees the app as: $HEALTH" ;;
  *) echo "Usage: bash $0 start|open|stop|status|update" >&2; exit 1 ;;
esac
