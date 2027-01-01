import re
import sys
import urllib.request
from pathlib import Path

VERSION = "18.0.0"
ROOT = f"https://www.unicode.org/Public/{VERSION}"
DISTINCT_FROM_LATIN = {ord(letter) for letter in "αγινρσυΘθ"}
RESULT = Path(__file__).parent.parent / "lib" / "confusables.ml"


def fetched(path: str) -> str:
    with urllib.request.urlopen(f"{ROOT}/{path}", timeout=60) as response:
        text = response.read().decode("utf-8-sig")
    if VERSION not in text[:600]:
        sys.exit(f"{path} is not from Unicode {VERSION}")
    return text


def name_characters() -> set[int]:
    pattern = re.compile(
        r"^([0-9A-F]+)(?:\.\.([0-9A-F]+))?\s*; XID_Continue", re.MULTILINE
    )
    return {
        code
        for first, last in pattern.findall(fetched("ucd/DerivedCoreProperties.txt"))
        for code in range(int(first, 16), int(last or first, 16) + 1)
    }


def prototypes() -> dict[int, list[int]]:
    allowed = name_characters()
    pattern = re.compile(r"^([0-9A-F]+) ;\t([0-9A-F ]+) ;\tMA", re.MULTILINE)
    return {
        int(source, 16): [int(code, 16) for code in target.split()]
        for source, target in pattern.findall(fetched("security/confusables.txt"))
        if int(source, 16) in allowed - DISTINCT_FROM_LATIN
    }


def escaped(codes: list[int]) -> str:
    return "".join(f"\\u{{{code:x}}}" for code in codes)


def main() -> None:
    entries = "\n".join(
        f'   ; 0x{source:x}, "{escaped(target)}"'
        for source, target in sorted(prototypes().items())
    )
    body = entries.replace("   ; ", "  [| ", 1)
    lookup = """
let prototype code =
  let rec search first last =
    if first > last
    then None
    else (
      let middle = (first + last) / 2 in
      let found, prototype = table.(middle) in
      if found = code
      then Some prototype
      else if found < code
      then search (middle + 1) last
      else search first (middle - 1))
  in
  search 0 (Array.length table - 1)
;;
"""
    RESULT.write_text(
        f"let table =\n{body}\n  |]\n;;\n{lookup}",
        encoding="utf-8",
        newline="\n",
    )


if __name__ == "__main__":
    main()
