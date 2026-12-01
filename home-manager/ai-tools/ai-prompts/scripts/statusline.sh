#!/usr/bin/env bash

input=$(cat)

# used_percentage is null early in a session and right after /compact. The separator is not
# whitespace: read collapses runs of whitespace IFS characters, so an empty field would shift the rest.
# rate_limits arrives only on subscription plans and only after the session's first response.
IFS=$'\x1f' read -r MODEL_DISPLAY CURRENT_DIR USED_PCT FIVE_HOUR_PCT SEVEN_DAY_PCT RATE_LIMITS < <(
        echo "$input" | jq -r '[.model.display_name // "", .workspace.current_dir // "", .context_window.used_percentage // "", .rate_limits.five_hour.used_percentage // "", .rate_limits.seven_day.used_percentage // "", .rate_limits // ""] | map(tostring) | join("\u001f")'
)

# Every session's status line runs this script on each update, so the log takes at most one line a
# minute across sessions; a race between two sessions can still add a second line for that minute.
if [ -n "$RATE_LIMITS" ]; then
        usage_dir=${XDG_STATE_HOME:-$HOME/.local/state}/claude-usage
        minute=$(date -u +%Y-%m-%dT%H:%MZ)
        if [ "$(cat "$usage_dir/last-minute" 2>/dev/null)" != "$minute" ] && mkdir -p "$usage_dir"; then
                echo "$minute" >"$usage_dir/last-minute"
                jq -cn --arg ts "$minute" --argjson rate_limits "$RATE_LIMITS" '{ts: $ts, rate_limits: $rate_limits}' \
                        >>"$usage_dir/rate-limits.jsonl"
        fi
fi

GIT_BRANCH=""

# The nearest .jj or .git decides: inside a jj workspace of a bare repo, git
# finds the bare root and would report its HEAD instead of this workspace's.
vcs_dir=$PWD
while [ "$vcs_dir" != / ] && [ ! -e "$vcs_dir/.jj" ] && [ ! -e "$vcs_dir/.git" ]; do
        vcs_dir=$(dirname "$vcs_dir")
done

if [ -d "$vcs_dir/.jj" ]; then
        # --ignore-working-copy: a status line must not snapshot the working copy.
        JJ_REF=$(jj --ignore-working-copy -R "$vcs_dir" log --no-graph -r @ \
                -T 'coalesce(bookmarks.join(" "), parents.map(|c| c.bookmarks().join(" ")).join(" "), "@ (" ++ change_id.short(8) ++ ")")' 2>/dev/null)
        if [ -n "$JJ_REF" ]; then
                GIT_BRANCH=" |  $JJ_REF"
        fi
elif git rev-parse &>/dev/null; then
        BRANCH=$(git branch --show-current)
        if [ -n "$BRANCH" ]; then
                GIT_BRANCH=" |  $BRANCH"
        else
                COMMIT_HASH=$(git rev-parse --short HEAD 2>/dev/null)
                if [ -n "$COMMIT_HASH" ]; then
                        GIT_BRANCH=" |  HEAD ($COMMIT_HASH)"
                fi
        fi
fi

if [[ ! $USED_PCT =~ ^[0-9]+(\.[0-9]*)?$ ]]; then
        CONTEXT="ctx _%"
else
        percentage=${USED_PCT%%.*}
        if [ "$percentage" -ge 90 ]; then
                color="\033[31m"
        elif [ "$percentage" -ge 70 ]; then
                color="\033[33m"
        else
                color="\033[32m"
        fi
        CONTEXT=$(echo -e "ctx ${color}${percentage}%\033[0m")
fi

LIMITS=""
if [[ $FIVE_HOUR_PCT =~ ^[0-9]+(\.[0-9]*)?$ ]]; then
        LIMITS=" | 5h ${FIVE_HOUR_PCT%%.*}%"
fi
if [[ $SEVEN_DAY_PCT =~ ^[0-9]+(\.[0-9]*)?$ ]]; then
        LIMITS="${LIMITS:- |} 7d ${SEVEN_DAY_PCT%%.*}%"
fi

echo "󰚩 ${MODEL_DISPLAY} |  ${CURRENT_DIR##*/}${GIT_BRANCH} |  ${CONTEXT}${LIMITS}"
