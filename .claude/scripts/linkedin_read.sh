#!/usr/bin/env bash
# linkedin_read.sh — read the user's LinkedIn feed into a JSON file, headless
# and with no AI.
#
# It opens the feed in the installed Chrome with the saved login, the file
# ~/.claude.json passes the playwright server as --storage-state, and runs
# skills/digest/feed_read.js in the page. Playwright is the copy npx keeps for
# @playwright/mcp, found at each run. FILE gets
#
#   {"url", "n": <posts>, "suggestions_skipped",
#    "posts": [{"link": "<the author's recent posts>" | "",
#               "articles": ["<address outside LinkedIn>"],
#               "text": ["<line>"]}]}           # comments and ads included
#
#   0  read: FILE is written
#   1  not read, the reason on stderr's last line; FILE is not written. A
#      login wall is cleared by
#      ~/.claude/scripts/playwright_login.sh https://www.linkedin.com/login
#   2  usage error
#
# Usage:
#   linkedin_read.sh FILE
#   linkedin_read.sh --self-test
#
# CLAUDE_JSON (default ~/.claude.json) exists for the self-test.
set -uo pipefail
case "${1:-}" in -h|--help) awk 'NR > 1 && !/^#/ { exit } NR > 1 { sub(/^# ?/, ""); print }' "$0"; exit 0 ;; esac
HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
SKILL="$HERE/../skills/digest"

refuse() { echo "linkedin_read.sh: $1" >&2; return 1; }  # <reason>

login_state() {
  jq -er '.mcpServers.playwright.args // [] | index("--storage-state") as $i
          | if $i == null then empty else .[$i + 1] end' "${CLAUDE_JSON:-$HOME/.claude.json}"
}

# The node_modules folder npx keeps @playwright/mcp in.
playwright_modules() {
  local bin
  bin=$(npx -y -p @playwright/mcp -c 'command -v playwright') || return 1
  [[ "$bin" == */.bin/playwright ]] || return 1
  echo "${bin%/.bin/playwright}"
}

read_feed() {  # <file>
  local state modules feed
  state=$(login_state) || { refuse "no saved login named in ${CLAUDE_JSON:-$HOME/.claude.json}"; return 1; }
  modules=$(playwright_modules) || { refuse "npx found no Playwright"; return 1; }
  feed=$(NODE_PATH="$modules" timeout 300 node "$SKILL/feed_open.cjs" "$state" "$SKILL/feed_read.js") \
    || { refuse "the feed did not open"; return 1; }
  jq -e '.n > 0' <<<"$feed" >/dev/null || { refuse "the feed showed no posts"; return 1; }
  printf '%s\n' "$feed" > "$1"
}

self_test() {
  # shellcheck source=/dev/null
  . ~/.claude/scripts/tap.sh
  local fx; fx=$(mktemp -d); trap 'rm -rf "$fx"' EXIT
  mkdir "$fx/bin"
  printf '#!/usr/bin/env bash\necho "${FAKE_BIN-/cache/node_modules/.bin/playwright}"\n' > "$fx/bin/npx"
  # A stand-in node: records its arguments and NODE_PATH, then prints $FAKE or fails on a wall.
  cat > "$fx/bin/node" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$NODE_PATH" "$2" > "$FX/node"
[[ "$FAKE" == wall ]] && { echo "LinkedIn login wall at /login" >&2; exit 1; }
printf '%s\n' "$FAKE"
EOF
  chmod +x "$fx/bin/"*
  echo '{"mcpServers":{"playwright":{"args":["-y","--storage-state","/s/state.json"]}}}' > "$fx/claude.json"
  go() { FX=$fx FAKE=$1 PATH="$fx/bin:$PATH" CLAUDE_JSON="${2:-$fx/claude.json}" "$HERE/linkedin_read.sh" "$fx/out.json" 2>"$fx/err"; }

  go '{"n":1,"posts":[{"text":["hi"]}]}'
  tap_is "a read feed is written to the file" "$?$(jq -r '.posts[0].text[0]' "$fx/out.json")" 0hi
  tap_is "Playwright loads from npx's copy, with the saved login" \
    "$(paste -sd ' ' "$fx/node")" "/cache/node_modules /s/state.json"

  rm "$fx/out.json"; go wall
  tap_is "a login wall fails and writes no file" "$?$([[ -e $fx/out.json ]] && echo file)" 1
  tap_like "a login wall is named" "$(cat "$fx/err")" "*login wall at /login*"
  go '{"n":0,"posts":[]}'
  tap_is "a feed with no posts fails and writes no file" "$?$([[ -e $fx/out.json ]] && echo file)" 1
  FAKE_BIN='' go '{"n":1}'
  tap_is "no Playwright fails by name" "$?$(cat "$fx/err")" "1linkedin_read.sh: npx found no Playwright"
  echo '{"mcpServers":{"playwright":{"args":["-y","@playwright/mcp"]}}}' >"$fx/bare.json"
  go '{"n":1}' "$fx/bare.json"
  tap_is "no saved login fails by name" "$?$(cat "$fx/err")" "1linkedin_read.sh: no saved login named in $fx/bare.json"
  tap_end
}

case "${1:-}" in
  --self-test) self_test ;;
  ''|-*) echo "Usage: $0 FILE | --self-test" >&2; exit 2 ;;
  *) read_feed "$1" ;;
esac
