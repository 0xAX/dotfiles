---
name: bash-script-stub
description: Create a new, empty Bash script from the user's standard template (strict mode, TRACE support, empty main), made executable. Use when the user asks for a "bash stub", "stub for a bash script", "new bash script" or similar, outside of a specific exercise site. For Exercism or other exercise stubs, use the exercise-stub skill when the project has one.
---

# Bash script stub

Creates a new Bash script that holds only the user's boilerplate. The user writes the body: never fill in `main`.

## Steps

1. **Path.** Use the path or name the user gives. Add `.sh` if the name has no extension. If no path is given, ask for one. If the file already exists, stop and tell the user: never overwrite it. Create missing parent directories.

2. **Description.** If the user describes what the script is for, turn that into a short `#` comment, wrapped at 80 columns (the whole line, `# ` included), with paragraphs separated by a bare `#` line. Keep the user's wording; do not invent details. With no description, remove the `<DESCRIPTION>` line and the blank line after it, so the shebang is followed by one blank line and then `set -o errexit`.

3. **Write the file.** Read `template.sh` in this skill's directory and copy it exactly, with the comment from step 2 in place of `<DESCRIPTION>`. The template lives in its own file because a slash command rewrites positional parameters in this text; never retype it from memory.

4. **Finish.**

   ```bash
   chmod +x <path>
   awk 'length > 80 { print FILENAME ":" FNR ": " length }' <path>
   ```

   The `awk` check must print nothing; re-wrap any line it reports. Do not run `shellcheck` or `bash -n`: the empty `main` is intentionally not valid yet.

Do not add argument parsing, usage text or a solution unless the user asks for it. Do not commit.
