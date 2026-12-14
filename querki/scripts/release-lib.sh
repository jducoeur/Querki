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

# Runs an sbt test alias or task with the full output in target/test-logs/<name>.log (name defaults to the alias),
# printing only a summary (test counts and failures). Exits with sbt's status, so a failure can't be masked.
run_sbt_tests() {
  local alias="$1" log="target/test-logs/${2:-$1}.log" rc=0
  mkdir -p target/test-logs
  info "Running sbt $alias (full log: $log)"
  sbt -batch "$alias" >"$log" 2>&1 || rc=$?
  # "Passed: Total" is munit's summary line (the golden tests in scala/golden); the rest are ScalaTest's:
  grep -E '\*\*\* FAILED|\*\*\* ABORTED|Tests: succeeded|All tests passed|Passed: Total|TESTS? FAILED|\[error\] (Failed|Error during)' "$log" | sed 's/^/  /' || true
  if ((rc != 0)); then
    die "sbt $alias failed (exit $rc); see $log"
  fi
  info "sbt $alias passed"
}

# Fetches <url> and checks that the version Querki reports in its page footer is <expected>.
# Versions before 3.0.1.0 don't report one; for those it only warns.
# Retries a few times (10s apart), since a freshly-updated environment can briefly still serve the old version.
check_served_version() {
  local url="$1" expected="$2" attempts="${3:-6}" page served=""
  for ((i = 1; i <= attempts; i++)); do
    if page=$(curl -fsSL --max-time 20 "$url"); then
      served=$(sed -n 's/.*<span class="_querkiVersion">v\([^<]*\)<\/span>.*/\1/p' <<<"$page" | head -1)
      if [[ -z "$served" ]]; then
        info "WARNING: $url doesn't report its version (expected $expected); can't verify it"
        return 0
      fi
      if [[ "$served" == "$expected" ]]; then
        info "$url is serving v$served"
        return 0
      fi
    fi
    if ((i < attempts)); then sleep 10; fi
  done
  [[ -n "$served" ]] || die "Couldn't fetch $url"
  die "$url is serving v$served, not v$expected"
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

# The public URL for each environment (Route53 names, not the raw Beanstalk CNAMEs).
public_url_for() {
  case "$1" in
    local) echo "http://localhost:9000/" ;;
    test) echo "https://test.querki.net/" ;;
    prod) echo "https://querki.net/" ;;
    *) die "Unknown environment '$1' -- expected 'local', 'test' or 'prod'" ;;
  esac
}

eb_env_field() { # <envName> <JMESPath field>
  aws_q elasticbeanstalk describe-environments --environment-names "$1" \
    --query "Environments[0].$2" --output text
}
