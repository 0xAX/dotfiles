#!/usr/bin/env bash
# PreToolUse hook for Bash: rejects commands that change files, so that all
# edits go through the Edit/Write tools, which show a diff and ask first.
# Writing to /tmp and /dev/null is allowed.

deny() {
  printf '{"hookSpecificOutput":{"hookEventName":"PreToolUse","permissionDecision":"deny","permissionDecisionReason":"%s. Change files only with the Edit or Write tool, so the user sees the diff."}}\n' "$1"
  exit 0
}

cmd=$(jq -er '.tool_input.command') || deny "edit-tool-only.sh could not read the command"

# Remove quoted text, so that a search pattern such as "a > b" is not taken for
# a redirect. Simple quoted words, such as paths, only lose their quotes.
# The text inside bash -c and eval is a command too, so it is put on its own line.
if grep -qE '(^|[^[:alnum:]_-])((ba|z|da)?sh[[:space:]]+-[a-z]*c|eval)([[:space:]]|$)' <<<"$cmd"; then
  cmd=$(tr "\"'" '\n\n' <<<"$cmd")
else
  cmd=$(sed -zE "s/\\\\\n/ /g; s/\\\\[\"']//g; s/\"([][:alnum:]_.\/~\$-]+)\"/\1/g; s/'([[:alnum:]_.\/~-]+)'/\1/g; s/'[^']*'/Q/g; s/\"[^\"]*\"/Q/g" <<<"$cmd")
fi

# Redirects: drop the harmless ones, then any ">" that is left writes a file.
rest=$(sed -E 's/[0-9]*>&[0-9-]+//g; s/[0-9&]*>>?[[:space:]]*(\/dev\/(null|stdout|stderr|tty)|\/tmp\/[^[:space:];|&)]*)//g; s/[-=|]>//g' <<<"$cmd")
if grep -q '>' <<<"$rest"; then
  deny "This command writes to a file with a redirect"
fi

# Commands: look at the first word of every part of the command line.
prefix='^[[:space:]{(!]*((then|do|else|sudo|command|exec|time|nohup|env|xargs([[:space:]]+-[^[:space:]]+)*|[A-Za-z_][A-Za-z0-9_]*=[^[:space:]]*)[[:space:]]+)*([^[:space:]]*/)?'
while IFS= read -r part; do
  if grep -qE "${prefix}(python|perl|ruby|node)[0-9.]*([[:space:]]|\$)" <<<"$part"; then
    deny "Scripts in python, perl, ruby and node are not allowed here"
  fi
  if grep -qE "${prefix}sed[[:space:]](.*[[:space:]])?(-[a-zA-Z]*i|--in-place)" <<<"$part"; then
    deny "sed -i changes files"
  fi
  if grep -qE "${prefix}(patch|truncate|git[[:space:]](.*[[:space:]])?apply)([[:space:]]|\$)" <<<"$part"; then
    deny "This command changes files"
  fi
  if grep -qE "${prefix}(cp|mv|tee|install)[[:space:]]" <<<"$part" &&
     ! grep -qE '[[:space:]]/tmp/[^[:space:]]*[[:space:])}]*$' <<<"$part"; then
    deny "cp, mv, tee and install are allowed only when they write to /tmp"
  fi
done < <(sed -E 's/-exec(dir)?[[:space:]]/\n/g; s/\$\(|`|[;|&]/\n/g' <<<"$cmd")

exit 0
