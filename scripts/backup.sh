#!/bin/bash
set -euo pipefail

export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"

# Prevent overlapping runs (e.g. after wake from sleep); kernel releases lock even on SIGKILL
if [[ "${_BACKUP_LOCKED:-}" != 1 ]]; then
    export _BACKUP_LOCKED=1
    rc=0
    lockf -ks -t 0 /tmp/local-backup.lock /bin/bash "$0" "$@" || rc=$?
    if (( rc == 75 )); then
        echo "$(date -Iseconds) backup already running, skipping"
        exit 0
    fi
    exit "$rc"
fi

# Skip cleanly when offline
if ! nc -zw3 s3.us-east-005.backblazeb2.com 443 2>/dev/null; then
    echo "$(date -Iseconds) offline (cannot reach B2), skipping"
    exit 0
fi

export AWS_ACCESS_KEY_ID="$(pass AWS_ACCESS_KEY_ID)"
export AWS_SECRET_ACCESS_KEY="$(pass AWS_SECRET_ACCESS_KEY)"
export RESTIC_REPOSITORY="s3:s3.us-east-005.backblazeb2.com/restic-backup-ladl"
export RESTIC_PASSWORD="$(pass RESTIC_PASSWORD)"

# Exit code 3 means some source files could not be read, but the snapshot still succeeded
backup_rc=0
restic backup "$HOME/" \
    --exclude-caches \
    --exclude="$HOME/Library/**" \
    --exclude="$HOME/Downloads/**" \
    --exclude="$HOME/Movies/movie/**" \
    --exclude="$HOME/Movies/series/**" \
    --exclude="$HOME/OneDrive/**" \
    --exclude="$HOME/Music/**" \
    --exclude="$HOME/.Trash/**" \
    --exclude="$HOME/tidal/**" \
    --exclude="$HOME/.cache/**" \
    --exclude="$HOME/.venv/**" \
    --exclude="$HOME/.pyenv/**" \
    --exclude="$HOME/.npm/**" \
    --exclude="$HOME/.tldrc/**" \
    --exclude="$HOME/.antidote/**" \
    --exclude="$HOME/.emacs.d/var/**" \
    --exclude="$HOME/.local/share/nvim/**" \
    --exclude="$HOME/.local/share/yarn/**" \
    --exclude="$HOME/.local/share/uv/**" \
    --host MacBook_air \
    --group-by paths || backup_rc=$?

if (( backup_rc == 3 )); then
    echo "$(date -Iseconds) restic backup completed with warnings (some files unreadable)" >&2
elif (( backup_rc != 0 )); then
    exit "$backup_rc"
fi

restic forget \
    --host MacBook_air \
    --keep-within 1d \
    --keep-within-daily 30d \
    --keep-within-weekly 1y \
    --group-by paths

mkdir -p "$HOME/.cache"

# Prune (rewrites packs on B2, slow and billed per call) at most once a week
prune_stamp="$HOME/.cache/restic-last-prune"
if [ -z "$(find "$prune_stamp" -mtime -7 2>/dev/null)" ]; then
    restic prune && touch "$prune_stamp"
fi

# Verify a small slice of repository data at most once a month
check_stamp="$HOME/.cache/restic-last-check"
if [ -z "$(find "$check_stamp" -mtime -30 2>/dev/null)" ]; then
    restic check --read-data-subset=1% && touch "$check_stamp"
fi


