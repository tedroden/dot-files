#!/usr/bin/env bash
# Usage: log.sh <session-id> <slug> <summary> [--force]
# Handles all mechanical /log steps: date paths, mkdir, transcript, daily file, append.
# Pushes back with exit code 2 if nothing has changed since the last /log run
# in this session (unless --force is passed).
set -euo pipefail

SESSION_ID="$1"
SLUG="$2"
SUMMARY="$3"
FORCE="${4:-}"
SKILL_DIR="$(cd "$(dirname "$0")" && pwd)"

STATE_DIR="$SKILL_DIR/state"
STATE_FILE="$STATE_DIR/$SESSION_ID.sig"
mkdir -p "$STATE_DIR"

# Push back if nothing has happened since the last /log run in this session.
SIG=$(python3 "$SKILL_DIR/signature.py" "$SESSION_ID")
if [ "$FORCE" != "--force" ] && [ -f "$STATE_FILE" ]; then
  PREV_SIG=$(cat "$STATE_FILE")
  if [ "$SIG" = "$PREV_SIG" ]; then
    echo "No new conversation content since the last /log in this session." >&2
    echo "Re-run with --force as the 4th argument to log anyway." >&2
    exit 2
  fi
fi

# Date components
YEAR=$(date +%Y)
MONTH=$(date +%m)
DAY=$(date +%d)
DOW=$(date +%A)       # Thursday
MON=$(date +%B)       # April
DAYNUM=$(date +%-d)   # 16 (no leading zero)
TIME=$(date "+%-I:%M%p" | tr '[:upper:]' '[:lower:]')  # 1:27pm

# Ordinal suffix
case "$DAYNUM" in
  1|21|31) SUFFIX="st" ;;
  2|22)    SUFFIX="nd" ;;
  3|23)    SUFFIX="rd" ;;
  *)       SUFFIX="th" ;;
esac

DIR="$HOME/Dropbox/mem/$YEAR/$MONTH/$DAY"
DAILY="$DIR/$YEAR-$MONTH-$DAY.md"
TRANSCRIPT="$DIR/$SLUG.md"

mkdir -p "$DIR"

# Save transcript
python3 "$SKILL_DIR/transcript.py" "$SESSION_ID" "$TRANSCRIPT"

# Create daily file if missing
if [ ! -f "$DAILY" ]; then
  cat > "$DAILY" << EOF
---
Daily: $DOW, $MON ${DAYNUM}${SUFFIX}, $YEAR
Created: $TIME
---
EOF
fi

# Append log entry
cat >> "$DAILY" << EOF

# claude: $SUMMARY
Transcript: [$SLUG]($SLUG.md)
Resume: \`claude --resume $SESSION_ID\`
EOF

# Record signature so the next /log in this session can detect no-op runs.
echo "$SIG" > "$STATE_FILE"

echo "Logged to $DAILY"
