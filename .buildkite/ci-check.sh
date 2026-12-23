#!/usr/bin/env bash
set -euo pipefail

# The 'symbolize' volume is persisted by Buildkite at .nix-cache and .buck-cache
CACHE_DIR="$(pwd)/.nix-cache"
BUCK_CACHE_DIR="$(pwd)/.buck-cache"
BUCK_CONFIG_LOCAL="$(pwd)/.buckconfig.local"
BUCK_CONFIG_CREATED=0
CACHE_LINK_DIR=""
DAEMON_LOG=""
BAZEL_REMOTE_LOG=""
BAZEL_REMOTE_PID_FILE=""
DEVENV_FLAKE="github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv"

stop_bazel_remote() {
  if [[ -n "$BAZEL_REMOTE_PID_FILE" && -f "$BAZEL_REMOTE_PID_FILE" ]]; then
    local pid
    pid="$(cat "$BAZEL_REMOTE_PID_FILE" 2>/dev/null || true)"
    if [[ -n "$pid" ]] && kill -0 "$pid" 2>/dev/null; then
      kill -TERM "$pid" 2>/dev/null || true
      for _ in {1..50}; do
        if ! kill -0 "$pid" 2>/dev/null; then break; fi
        sleep 0.1
      done
      if kill -0 "$pid" 2>/dev/null; then
        kill -KILL "$pid" 2>/dev/null || true
      fi
    fi
    rm -f "$BAZEL_REMOTE_PID_FILE"
  fi
}

cleanup() {
  stop_bazel_remote
  if [[ "$BUCK_CONFIG_CREATED" -eq 1 ]]; then
    rm -f "$BUCK_CONFIG_LOCAL"
  fi
  if [[ -n "$BAZEL_REMOTE_LOG" ]]; then
    rm -f "$BAZEL_REMOTE_LOG"
  fi
  if [[ -n "$CACHE_LINK_DIR" ]]; then
    rm -rf "$CACHE_LINK_DIR"
  fi
  if [[ -n "$DAEMON_LOG" ]]; then
    rm -f "$DAEMON_LOG"
  fi
}
trap cleanup EXIT

report_cache_size() {
  local dir="$1"
  if [[ -d "$dir" ]]; then
    du -shH "$dir"
  else
    echo "Cache dir $dir does not exist"
  fi
}

echo "+++ :nix: Installing Determinate Nix"
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix/tag/v3.14.0 | sh -s -- install linux \
  --determinate \
  --init none \
  --no-confirm

. /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh

echo "+++ :nix: Starting Determinate Daemon"
# Run the enterprise daemon in the background to enable optimized caching
DAEMON_LOG="$(mktemp /tmp/determinate-nixd.XXXXXXXX.log)"
nohup determinate-nixd daemon </dev/null >"$DAEMON_LOG" 2>&1 &
for i in {1..50}; do
  if determinate-nixd status &>/dev/null; then break; fi
  sleep 0.1
done
if ! determinate-nixd status &>/dev/null; then
  echo "ERROR: determinate-nixd failed to become ready" >&2
  cat "$DAEMON_LOG" >&2
  exit 1
fi

echo "+++ :nix: Building Environment"
echo "--- :nix: Nix cache size before build"
report_cache_size "$CACHE_DIR"

mkdir -p "$CACHE_DIR"
CACHE_LINK_DIR="$(mktemp -d /tmp/symbolize-nix-cache.XXXXXXXX)"
ln -s "$CACHE_DIR" "$CACHE_LINK_DIR/cache"
CACHE_URI="file://$CACHE_LINK_DIR/cache"

echo "--- :nix: Building pinned Devenv 2.2.2"
# Point Nix to the 'symbolize' volume for instant binary substitution.
DEVENV_STORE_PATH="$(nix build --verbose --no-link --print-out-paths \
  --extra-substituters "$CACHE_URI?priority=10&trusted=1" \
  "$DEVENV_FLAKE")"
if [[ -z "$DEVENV_STORE_PATH" || ! -x "$DEVENV_STORE_PATH/bin/devenv" ]]; then
  echo "ERROR: failed to build pinned Devenv binary: '$DEVENV_STORE_PATH'" >&2
  exit 1
fi
export PATH="$DEVENV_STORE_PATH/bin:$PATH"

echo "--- :nix: Building Devenv CI shell"
BUILD_JSON="$(devenv --no-tui --profile ci \
  --nix-option extra-substituters "$CACHE_URI?priority=10&trusted=1" \
  build shell)"
SHELL_STORE_PATH="$(printf '%s\n' "$BUILD_JSON" | sed -n 's/.*"shell":[[:space:]]*"\([^"]*\)".*/\1/p')"
if [[ -z "$SHELL_STORE_PATH" || ! -e "$SHELL_STORE_PATH" ]]; then
  echo "ERROR: failed to extract shell store path from devenv build output:" >&2
  printf '%s\n' "$BUILD_JSON" >&2
  exit 1
fi

echo "--- :nix: Syncing to 'symbolize' volume"
# Populate .nix-cache right after the builds succeed (before 0 check);
# Buildkite commits the updated cache volume only when the job passes.
# The shell store path closure includes the devenv-profile and tasks.json store paths.
nix copy --quiet --to "$CACHE_URI?compression=zstd&parallel-compression=true" \
  "$DEVENV_STORE_PATH" "$SHELL_STORE_PATH"

echo "--- :nix: Nix cache size after sync"
report_cache_size "$CACHE_DIR"

echo "+++ :symbolize: Running 0 check --release"
mkdir -p "$BUCK_CACHE_DIR"
echo "--- :buck2: Buck2 cache size before 0 check"
report_cache_size "$BUCK_CACHE_DIR"

BAZEL_REMOTE_LOG="$(mktemp /tmp/bazel-remote.XXXXXXXX.log)"
BAZEL_REMOTE_PID_FILE="$(mktemp /tmp/bazel-remote.XXXXXXXX.pid)"

# Ephemeral local config for CI: fs_hash_crawler (no watchman in CI profile),
# SHA-256 REAPI cache uploads to the loopback bazel-remote instance, and the
# CI execution platform that enables remote cache reads and uploads.
if [[ -e "$BUCK_CONFIG_LOCAL" ]]; then
  echo "ERROR: refusing to overwrite pre-existing $BUCK_CONFIG_LOCAL" >&2
  exit 1
fi
BUCK_CONFIG_CREATED=1
cat >"$BUCK_CONFIG_LOCAL" <<'EOF'
[buck2]
  file_watcher = fs_hash_crawler
  digest_algorithms = SHA256
  default_allow_cache_upload = true

[buck2_re_client]
  action_cache_address = 127.0.0.1:9092
  engine_address = 127.0.0.1:9092
  cas_address = 127.0.0.1:9092
  tls = false
  instance_name = symbolize

[build]
  execution_platforms = dev_buck//:ci_execution_platform
EOF

CHECK_STATUS=0
devenv --no-tui --profile ci \
  --nix-option extra-substituters "$CACHE_URI?priority=10&trusted=1" \
  shell -- bash -euo pipefail -c '
    buck_cache_dir="$1"
    log_file="$2"
    pid_file="$3"
    bazel_remote_pid=""
    check_status=0

    inner_cleanup() {
      local dump_log=0
      buck2 kill >/dev/null 2>&1 || true
      if [[ -n "$bazel_remote_pid" ]]; then
        if ! kill -0 "$bazel_remote_pid" 2>/dev/null; then
          echo "ERROR: bazel-remote exited unexpectedly during 0 check" >&2
          dump_log=1
        else
          kill -TERM "$bazel_remote_pid" 2>/dev/null || true
          wait "$bazel_remote_pid" 2>/dev/null || true
        fi
        bazel_remote_pid=""
      fi
      if [[ "$check_status" -ne 0 || "$dump_log" -eq 1 ]] && [[ -s "$log_file" ]]; then
        echo "--- :buck2: bazel-remote log" >&2
        tail -n 100 "$log_file" >&2
      fi
      rm -f "$pid_file"
    }
    trap inner_cleanup EXIT

    bazel-remote \
      --dir "$buck_cache_dir" \
      --max_size 6 \
      --grpc_address 127.0.0.1:9092 \
      --http_address 127.0.0.1:9093 \
      </dev/null >"$log_file" 2>&1 &
    bazel_remote_pid=$!
    echo "$bazel_remote_pid" >"$pid_file"

    ready=0
    for _ in {1..50}; do
      if ! kill -0 "$bazel_remote_pid" 2>/dev/null; then
        echo "ERROR: bazel-remote exited before becoming ready" >&2
        cat "$log_file" >&2
        exit 1
      fi
      if python3 -c "import socket; s = socket.create_connection((\"127.0.0.1\", 9092), 0.1); s.close()" 2>/dev/null; then
        ready=1
        break
      fi
      sleep 0.1
    done
    if [[ "$ready" -ne 1 ]]; then
      echo "ERROR: bazel-remote failed to listen on 127.0.0.1:9092" >&2
      cat "$log_file" >&2
      exit 1
    fi

    buck2 kill >/dev/null 2>&1 || true

    0 check --release || check_status=$?
    exit "$check_status"
  ' _ "$BUCK_CACHE_DIR" "$BAZEL_REMOTE_LOG" "$BAZEL_REMOTE_PID_FILE" || CHECK_STATUS=$?

rm -f "$BUCK_CONFIG_LOCAL"
BUCK_CONFIG_CREATED=0

echo "--- :buck2: Buck2 cache size after 0 check"
report_cache_size "$BUCK_CACHE_DIR"

exit "$CHECK_STATUS"
