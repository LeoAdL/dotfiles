#!/bin/bash
set -euo pipefail

export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"

if [[ "${_SYNC_LOCKED:-}" != 1 ]]; then
    export _SYNC_LOCKED=1
    rc=0
    lockf -ks -t 0 /tmp/local-sync.lock /bin/bash "$0" "$@" || rc=$?
    if (( rc == 75 )); then
        exit 0
    fi
    exit "$rc"
fi

# Refuse to sync if source dir is missing or empty (prevents wiping remote)
SRC="$HOME/sync/core"
if [[ ! -d "$SRC" ]] || [[ -z "$(ls -A "$SRC" 2>/dev/null)" ]]; then
    echo "$(date -Iseconds) sync source missing or empty ($SRC), skipping" >&2
    exit 1
fi

# Skip cleanly when offline
if ! nc -zw3 api.backblazeb2.com 443 2>/dev/null; then
    exit 0
fi

export RCLONE_PASSWORD_COMMAND="pass rclone"
export RCLONE_FAST_LIST=1
export RCLONE_TRANSFERS=16
export RCLONE_ORDER_BY="size,mixed,75"
rclone sync \
    --create-empty-src-dirs \
    --max-delete 100 \
    --stats-one-line \
    --stats=0 \
    --log-level NOTICE \
    "$SRC" safe:

