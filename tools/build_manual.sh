#!/usr/bin/env bash
#
# build_manual.sh - regenerate www/manual.html from the Word user handbook.
#
# the handbook in docs/ is the master copy: edit it in Word, then re-run this script and the user Handbook tab picks up the new version.
#
# usage: ./tools/build_manual.sh

set -euo pipefail
cd "$(dirname "$0")/.."

SRC="docs/Text_S2_VibReport-v1.0.0_User_Handbook.docx"
OUT="www/manual.html"
PDF_SRC="docs/Text_S2_VibReport-v1.0.0_User_Handbook.pdf"   
PDF_OUT="www/VibReport_User_Handbook.pdf"
MAX_PX=1000          
MAX_COLOURS=256     
PAGE_WIDTH=1100px    
                    

command -v pandoc >/dev/null || { echo "ERROR: pandoc not found on PATH."; exit 1; }
python3 -c "import PIL" 2>/dev/null || { echo "ERROR: python3 w/ Pillow is needed to shrink the images (pip install pillow)."; exit 1; }
[ -f "$SRC" ] || { echo "ERROR: $SRC not found."; exit 1; }

TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "-> shrinking images inside a temporary copy of the handbook"
python3 - "$SRC" "$TMP/shrunk.docx" "$MAX_PX" "$MAX_COLOURS" <<'PY'
import io, os, shutil, sys, zipfile
from PIL import Image

src, dst, max_px, max_colours = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
before = after = 0

with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:
    for item in zin.infolist():
        data = zin.read(item.filename)
        if item.filename.startswith("word/media/"):
            before += len(data)
            try:
                im = Image.open(io.BytesIO(data))
                if im.width > max_px:
                    im = im.resize((max_px, round(im.height * max_px / im.width)), Image.LANCZOS)
                im = im.convert("RGBA").quantize(colors=max_colours, method=Image.FASTOCTREE)
                buf = io.BytesIO()
                im.save(buf, format="PNG", optimize=True)
                if buf.tell() < len(data):
                    data = buf.getvalue()
            except Exception as e:
                print(f"   ! skipped {os.path.basename(item.filename)} ({e})")
            after += len(data)
        zout.writestr(item, data)

if before:
    print(f"   images {before/1048576:.1f} MB -> {after/1048576:.1f} MB")
PY

echo "-> converting to a self-contained page"
mkdir -p "$(dirname "$OUT")"


pandoc --from=docx+styles "$TMP/shrunk.docx" --embed-resources --standalone --toc --toc-depth=3 \
       --lua-filter=tools/promote_headings.lua --css=tools/manual.css \
       -V maxwidth="$PAGE_WIDTH" -o "$OUT"


# moving table of contents
echo "-> repositioning the table of contents"
python3 - "$OUT" <<'PY'
import re, sys
path = sys.argv[1]
html = open(path, encoding="utf-8").read()

nav = re.search(r'<nav id="TOC".*?</nav>\n?', html, re.S)
if not nav:
    print("   ! no table of contents found - left as is")
    raise SystemExit

block = nav.group(0)
html = html.replace(block, "", 1)

# the title block is everything before the first real section, so the first <h1> is the anchor.
first_h1 = re.search(r'<h1\b', html)
if not first_h1:
    print("   ! no <h1> found - contents page left at the top")
    open(path, "w", encoding="utf-8").write(block + html)
    raise SystemExit

heading = '<h2 class="manual-toc-heading">Table of Contents</h2>\n'
at = first_h1.start()
open(path, "w", encoding="utf-8").write(html[:at] + heading + block + html[at:])
print("   contents page moved below the title block")
PY


# the handbook is shown in an iframe, so external links would otherwise load INSIDE it - where activity doesnt count towards the idle timeout,
# there is no address bar, and sign-ins can fail. Open them in a new tab instead. In-page (#) links are left alone.
echo "-> making external links open in a new tab"
python3 - "$OUT" <<'PY'
import re, sys
path = sys.argv[1]
html = open(path, encoding="utf-8").read()

def add_target(m):
    tag = m.group(0)
    if re.search(r'\btarget=', tag):
        return tag
    return tag[:-1] + ' target="_blank" rel="noopener noreferrer">'

html, n = re.subn(r'<a\b[^>]*\bhref="https?://[^"]*"[^>]*>', add_target, html)
open(path, "w", encoding="utf-8").write(html)
print(f"   {n} external links updated")
PY


if [ -f "$PDF_SRC" ]; then
  cp "$PDF_SRC" "$PDF_OUT"
  echo "-> copied PDF for download ($(du -h "$PDF_OUT" | cut -f1))"
else
  echo "-> no PDF at $PDF_SRC - download button will be hidden"
  rm -f "$PDF_OUT"
fi

echo "-> done: $OUT ($(du -h "$OUT" | cut -f1))"
