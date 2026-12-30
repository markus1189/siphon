#!/usr/bin/env bash
# Starts the built executable against a mock Reddit: elfeed fetches a feed, and
# systemd gets the exit codes it expects. Run by `nix flake check`.
#
# Usage: daemon.sh SIPHON, with curl, emacs with elfeed, python3 and sqlite3 on
# the PATH.
set -euo pipefail

siphon=$1
tests=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
pids=()
trap 'kill "${pids[@]}" 2>/dev/null || true; rm -r "$work"' EXIT

fail() {
  echo "FAILED: $*" >&2
  cat "$work"/*.log >&2
  exit 1
}

# Waits for siphon's end. The line is a pattern for the last one it logged.
expect_end() {
  local code=$1 line=$2 actual=0
  wait "$daemon" || actual=$?
  [[ $actual == "$code" ]] || fail "exit code $actual instead of $code"
  # shellcheck disable=SC2053
  [[ $(tail -n 1 "$work/siphon.log") == $line ]] || fail "the last line is not: $line"
}

start() {
  "$siphon" "$@" 2>"$work/siphon.log" &
  daemon=$!
  pids+=("$daemon")
}

export REDDIT_CLIENT_ID=made-up-id REDDIT_CLIENT_SECRET=made-up-secret REDDIT_USER=made-up-user

start
expect_end 1 "<3>usage: siphon SETTINGS.dhall"
[[ $(wc -l <"$work/siphon.log") == 1 ]] || fail "more than one line"

# Without a locale, as in some services.
LC_ALL=C start "$work/é.dhall"
expect_end 1 "<3>cannot read the settings: *"

read -r port reddit < <(python3 -c '
import socket
free = [socket.socket() for _ in range(2)]
for s in free:
    s.bind(("127.0.0.1", 0))
print(*(s.getsockname()[1] for s in free))')
python3 "$tests/mock-reddit.py" "$reddit" 2>"$work/reddit.log" &
pids+=($!)

cat >"$work/settings.dhall" <<END
{ port = $port
, databasePath = "$work/siphon.db"
, tokenUrl = "http://127.0.0.1:$reddit"
, listingUrl = "http://127.0.0.1:$reddit"
}
END
start "$work/settings.dhall"
health() {
  curl --silent --show-error --retry 50 --retry-delay 0 --retry-max-time 20 --retry-connrefused --fail-with-body "http://localhost:$port/health"
}
[[ $(health) == ok ]] || fail "not healthy at the start"

export HOME=$work SIPHON_TEST_URL="http://localhost:$port/?subreddit=emacs&threshold=60&view=rss"
emacs --batch --load "$tests/elfeed.el" --eval '(ert-run-tests-batch-and-exit "over-http")' || fail "elfeed"

kill -TERM "$daemon"
expect_end 0 "<6>r/emacs, hot: 7 new posts in *"

start "$work/settings.dhall"
health >/dev/null
sqlite3 "$work/siphon.db" "DROP TABLE qualified"
curl --silent "http://localhost:$port/?subreddit=emacs&threshold=60" >/dev/null || true
expect_end 1 "<3>*no such table: qualified*"

if grep -r made-up "$work"/*.log; then fail "credentials in the log"; fi
