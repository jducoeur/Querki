# Shared helpers for the build / release / deploy mise tasks in mise-tasks/.
# Sourced, not run. Expects the QUERKI_* variables from mise.toml's [env] block.

set -euo pipefail

cd "${MISE_PROJECT_ROOT:-$(dirname "${BASH_SOURCE[0]}")/..}"

QUERKI_BUILD_SBT="${QUERKI_BUILD_SBT:-build.sbt}"
QUERKI_LOCAL_CONTAINER="querki-local"

die() { echo "ERROR: $*" >&2; exit 1; }
info() { echo "==> $*" >&2; }

# The single source of truth for the version: appV in build.sbt.
current_version() {
  local v
  v=$(sed -n 's/^lazy val appV = "\(.*\)"[[:space:]]*$/\1/p' "$QUERKI_BUILD_SBT")
  [[ -n "$v" ]] || die "Couldn't find 'lazy val appV = \"...\"' in $QUERKI_BUILD_SBT"
  echo "$v"
}

is_snapshot() { [[ "$1" == *-SNAPSHOT ]]; }

validate_version() {
  [[ "$1" =~ ^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+(-SNAPSHOT)?$ ]] ||
    die "'$1' isn't a valid Querki version (epoch.major.minor.patch, optionally -SNAPSHOT)"
}

aws_q() { aws --region "$QUERKI_AWS_REGION" "$@"; }

ecr_image() { echo "$QUERKI_ECR_REGISTRY/$QUERKI_ECR_REPO:$1"; }

ecr_has_tag() {
  aws_q ecr describe-images --repository-name "$QUERKI_ECR_REPO" --image-ids "imageTag=$1" >/dev/null 2>&1
}

ecr_login() {
  info "Logging Docker into ECR"
  aws_q ecr get-login-password | docker login --username AWS --password-stdin "$QUERKI_ECR_REGISTRY" >/dev/null
}

require_docker() {
  docker info >/dev/null 2>&1 || die "Docker isn't running -- start Docker Desktop first"
}

# Maps "test" / "prod" to the Beanstalk application and environment names.
eb_app_for() {
  case "$1" in
    test) echo "querki-test" ;;
    prod) echo "querki-prod" ;;
    *) die "Unknown environment '$1' -- expected 'test' or 'prod'" ;;
  esac
}
eb_env_for() {
  case "$1" in
    test) echo "Querki-test-env" ;;
    prod) echo "Querki-prod-env" ;;
    *) die "Unknown environment '$1' -- expected 'test' or 'prod'" ;;
  esac
}

eb_env_field() { # <envName> <JMESPath field>
  aws_q elasticbeanstalk describe-environments --environment-names "$1" \
    --query "Environments[0].$2" --output text
}
