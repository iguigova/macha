#!/usr/bin/env bash
# one_page_pdf.sh — print an application document as a PDF that must fit one page.
#
# Refuses a page whose stylesheet, or a stylesheet that one imports, is not
# readable, since it would print unstyled. Removes the PDF and picture an
# earlier run left, prints with headless Chrome, and counts the pages.
#
#   0   one page; prints the path of its picture, a PNG beside the PDF
#   1   more than one page; prints the count and the text past the first
#   2   usage, or a page or stylesheet that is not readable
#   75  Chrome or a PDF tool gave no answer
#
# Usage:
#   one_page_pdf.sh <page.html> <out.pdf>
#   one_page_pdf.sh --self-test
set -uo pipefail
case "${1:-}" in -h|--help) awk 'NR > 1 && !/^#/ { exit } NR > 1 { sub(/^# ?/, ""); print }' "$0"; exit 0 ;; esac

LINKED='href="\K[^"]+\.css(?=")'
IMPORTED='@import url\("\K[^"]+'

refuse() { echo "one_page_pdf: $2" >&2; exit "$1"; }  # <exit code> <reason>

# paths — each path a file names, from the folder that file is in.
paths() {  # <pattern> <file>
  grep -oP -- "$1" "$2" | sed "s|^|$(dirname "$2")/|"
}

# stylesheets — every stylesheet the page needs, one a line.
stylesheets() {  # <page>
  local sheet
  while IFS= read -r sheet; do
    printf '%s\n' "$sheet"
    [[ ! -r "$sheet" ]] || paths "$IMPORTED" "$sheet"
  done < <(paths "$LINKED" "$1")
}

require_styled() {  # <page>
  local sheet sheets
  sheets=$(stylesheets "$1")
  [[ -n "$sheets" ]] || refuse 2 "$1 links no stylesheet, so it would print unstyled"
  while IFS= read -r sheet; do
    [[ -r "$sheet" ]] || refuse 2 "no stylesheet at $sheet, so the page would print unstyled"
  done <<<"$sheets"
}

print_pdf() {  # <page> <pdf> <profile>
  timeout 45 google-chrome --headless=new --user-data-dir="$3" --no-pdf-header-footer \
    --print-to-pdf="$2" "file://$1" >&2
  [[ -s "$2" ]] || refuse 75 "Chrome wrote no PDF"
}

page_count() { pdfinfo "$1" | awk '/^Pages:/ { print $2 }'; }  # <pdf>

self_test() {
  # shellcheck source=/dev/null
  . "$HOME/.claude/scripts/tap.sh"
  local d self
  self="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/$(basename "${BASH_SOURCE[0]}")"
  d=$(mktemp -d); mkdir "$d/bin" "$d/out" "$d/css"
  # The stand-ins: Chrome writes the PDF, pdfinfo counts PAGES, pdftotext prints
  # the text from the page asked for, and pdftoppm writes the picture.
  # shellcheck disable=SC2016  # the stand-ins expand these when they run
  printf '%s\n' '#!/usr/bin/env bash' 'echo "$*" >> "$LOG"; echo "chrome says why" >&2' '[[ -z "${DEAD:-}" ]] || exit 1' \
    'for a in "$@"; do case "$a" in --print-to-pdf=*) echo x > "${a#*=}" ;; esac; done' > "$d/bin/google-chrome"
  # shellcheck disable=SC2016
  printf '%s\n' '#!/usr/bin/env bash' '[[ -z "$PAGES" ]] || echo "Pages:   $PAGES"' > "$d/bin/pdfinfo"
  # shellcheck disable=SC2016
  printf '%s\n' '#!/usr/bin/env bash' 'echo "text from page $2"' > "$d/bin/pdftotext"
  # shellcheck disable=SC2016
  printf '%s\n' '#!/usr/bin/env bash' '[[ -n "${BLIND:-}" ]] || echo x > "${*: -1}.png"' > "$d/bin/pdftoppm"
  chmod +x "$d/bin/"*
  echo '<link rel="stylesheet" href="../css/style.css"><p>x' > "$d/out/cv.html"
  echo '<p>x' > "$d/out/bare.html"
  echo '@import url("../brand.css") layer(brand);' > "$d/css/style.css"
  echo 'p {}' > "$d/brand.css"
  run() { (cd "$d/out" && PATH="$d/bin:$PATH" LOG="$d/log" "$self" "$@" 2>"$d/err"; echo "exit $?"); }

  tap_is "a page that fits says where its picture is" "$(PAGES=1 run cv.html A_CV.pdf)" "$d/out/A_CV.png"$'\nexit 0'
  tap_run "the PDF and its picture are written" test -s "$d/out/A_CV.pdf" -a -s "$d/out/A_CV.png"
  tap_like "a relative page reaches Chrome as a whole path" "$(cat "$d/log")" "*file://$d/out/cv.html*"
  tap_like "what Chrome says is kept" "$(cat "$d/err")" "*chrome says why*"
  tap_is "a page that runs over shows the text past the first page" \
    "$(PAGES=2 run cv.html A_CV.pdf)" $'pages: 2\ntext from page 2\nexit 1'
  tap_fails "a page that runs over leaves no earlier picture" test -e "$d/out/A_CV.png"
  tap_is "a dead Chrome is no answer, whatever an earlier run left" "$(PAGES=1 DEAD=1 run cv.html A_CV.pdf)" "exit 75"
  tap_fails "a dead Chrome leaves no earlier PDF to upload" test -e "$d/out/A_CV.pdf"
  tap_is "a PDF whose pages cannot be counted is no answer" "$(PAGES='' run cv.html A_CV.pdf)" "exit 75"
  tap_is "a page with no picture is no answer" "$(PAGES=1 BLIND=1 run cv.html A_CV.pdf)" "exit 75"
  tap_is "a page that links no stylesheet is refused" "$(PAGES=1 run bare.html A_CV.pdf)" "exit 2"
  rm "$d/brand.css"
  tap_is "a stylesheet whose import is missing is refused" "$(PAGES=1 run cv.html A_CV.pdf)" "exit 2"
  tap_like "the refusal names the missing import" "$(cat "$d/err")" "*brand.css*"
  rm "$d/css/style.css"
  tap_is "a missing stylesheet is refused" "$(PAGES=1 run cv.html A_CV.pdf)" "exit 2"
  tap_is "a page that is not there is a usage error" "$(run none.html A_CV.pdf)" "exit 2"
  tap_is "an output that is no PDF is a usage error" "$(run cv.html cv.html)" "exit 2"
  tap_run "a refused output is left as it was" test -s "$d/out/cv.html"
  tap_is "a missing argument is a usage error" "$(run cv.html)" "exit 2"
  rm -rf "$d"
  tap_end
}
case "${1:-}" in --self-test) self_test ;; esac

[[ $# -eq 2 ]] || refuse 2 "a page and a PDF, see --help"
[[ -r "$1" ]] || refuse 2 "no page at $1"
[[ "$2" == *.pdf ]] || refuse 2 "the output is a .pdf, not $2"
page=$(realpath "$1")
pdf=$(realpath -m "$2")
picture=${pdf%.pdf}.png
require_styled "$page"
rm -f "$pdf" "$picture"
scratch=$(mktemp -d) || exit 2; trap 'rm -rf "$scratch"' EXIT

print_pdf "$page" "$pdf" "$scratch"
pages=$(page_count "$pdf")
[[ -n "$pages" ]] || refuse 75 "pdfinfo counted no pages"
if [[ "$pages" -ne 1 ]]; then
  echo "pages: $pages"
  pdftotext -f 2 "$pdf" -
  exit 1
fi
pdftoppm -r 110 -png -singlefile "$pdf" "${picture%.png}" >&2
[[ -s "$picture" ]] || refuse 75 "pdftoppm drew no picture"
echo "$picture"
