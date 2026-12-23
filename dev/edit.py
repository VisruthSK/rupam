import difflib
import re
import sys
from pathlib import Path

check = sys.argv[1:] == ["--check"]
if sys.argv[1:] not in ([], ["--check"]):
    sys.exit("usage: edit.py [--check] < blocks")

text = sys.stdin.read()
edits = {}
for block in re.split(r"(?m)^@@@ FILE ", text)[1:]:
    header, _, body = block.partition("\n")
    path = header.strip()
    pairs = edits.setdefault(path, [])
    for chunk in re.split(r"(?m)^<<<<\n", body)[1:]:
        old, _, rest = ("\n" + chunk).partition("\n====\n")
        new, _, _ = ("\n" + rest).partition("\n>>>>")
        pairs.append((old[1:], new[1:]))

contents = {}
for path, pairs in edits.items():
    s = Path(path).read_text(encoding="utf-8")
    for old, new in pairs:
        if s.count(old) != 1:
            sys.exit(f"{path}: expected one match, found {s.count(old)}:\n{old[:200]}")
        s = s.replace(old, new, 1)
    contents[path] = s
if check:
    for path, s in contents.items():
        before = Path(path).read_text(encoding="utf-8")
        sys.stdout.writelines(
            difflib.unified_diff(
                before.splitlines(keepends=True),
                s.splitlines(keepends=True),
                fromfile=f"a/{path}",
                tofile=f"b/{path}",
            )
        )
    sys.exit(0)
for path, s in contents.items():
    Path(path).write_text(s, encoding="utf-8", newline="\n")
print("edited " + ", ".join(contents))
