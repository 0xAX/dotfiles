#!/usr/bin/env bash

# Reject em-dashes in text Claude writes.
#
# PreToolUse (Write|Edit|MultiEdit|NotebookEdit): deny the edit when the new
# text contains an em-dash, so Claude rewrites it.
#
# Stop: when the last reply contains an em-dash, block the stop once so Claude
# writes the reply again without it. stop_hook_active prevents a loop.

set -o nounset
set -o pipefail

DASH=$'—'

input=$(cat)
event=$(jq -r '.hook_event_name // empty' <<<"$input")

case "$event" in
PreToolUse)
    text=$(jq -r '
        .tool_input
        | [.content, .new_string, .new_source, (.edits[]?.new_string)]
        | map(select(. != null)) | join("\n")' <<<"$input")
    if [[ "$text" == *"$DASH"* ]]; then
        jq -n --arg d "$DASH" '{hookSpecificOutput: {
            hookEventName: "PreToolUse",
            permissionDecision: "deny",
            permissionDecisionReason: ("Em-dash (" + $d + ") is not allowed."
                + " Rewrite the text without it: use a hyphen, a comma,"
                + " a colon or two sentences, also in quoted text.")}}'
    fi
    ;;
Stop)
    [[ $(jq -r '.stop_hook_active // false' <<<"$input") == "true" ]] && exit 0
    text=$(jq -r '.last_assistant_message // empty' <<<"$input")
    if [[ -z "$text" ]]; then
        transcript=$(jq -r '.transcript_path // empty' <<<"$input")
        [[ -r "$transcript" ]] || exit 0
        text=$(jq -rs '
            map(select(.type == "assistant")) | last // {}
            | [.message.content[]? | select(.type == "text") | .text]
            | join("\n")' "$transcript")
    fi
    if [[ "$text" == *"$DASH"* ]]; then
        jq -n --arg d "$DASH" '{decision: "block",
            reason: ("Your last reply contains an em-dash (" + $d + ")."
                + " Write the reply again without any em-dash.")}'
    fi
    ;;
esac

exit 0
