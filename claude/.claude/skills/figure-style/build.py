"""Fill the fonts and scales.js into a page made from template.html.

    uv run --no-project ~/.claude/skills/figure-style/build.py PAGE.src.html PAGE.html
"""

import base64
import sys
from pathlib import Path

here = Path(__file__).resolve().parent
source, output = map(Path, sys.argv[1:3])
if source.resolve() == output.resolve():
    sys.exit("give the built page another name: the source is what later edits change")
page = source.read_text()
parts = {
    "@@REG@@": base64.b64encode((here / "fonts/DejaVuSans.woff2").read_bytes()).decode(),
    "@@BOLD@@": base64.b64encode((here / "fonts/DejaVuSans-Bold.woff2").read_bytes()).decode(),
    "@@SCALES@@": (here / "scales.js").read_text(),
}
for key, value in parts.items():
    if key not in page:
        sys.exit(f"{source} has no {key}: start from {here / 'template.html'}")
    page = page.replace(key, value)
output.parent.mkdir(parents=True, exist_ok=True)
output.write_text(page)
print(f"{output}: {len(page.encode()) / 1e3:.0f} kB")
