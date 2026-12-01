import random
import sys
import tempfile
from pathlib import Path

scope = {}
for path in sys.argv[1:]:
    exec(Path(path).read_text(encoding="utf-8"), scope)

pl = scope["pl"]
columns = {"id": "Int64", "x": "Float64", "text": "String", "day": "Date"}
pieces = ["plain", '"quoted"', '"two\nlines"', '"a ""b"" c"', '"crlf\r\nend"', "", "NA", '"NA"', "é"]


def cells(rng, i):
    number = rng.choice(["1.5", "", "NA", "-2e3", "NaN"])
    return f"{i},{number},{rng.choice(pieces)},{rng.choice(['2024-02-29', ''])}"


with tempfile.TemporaryDirectory() as directory:
    source, target = Path(directory, "source.csv"), Path(directory, "target.arrow")
    for seed in range(60):
        rng = random.Random(seed)
        newline = rng.choice(["\n", "\r\n"])
        body = newline.join(["id,x,text,day"] + [cells(rng, i) for i in range(rng.randint(1, 60))])
        source.write_bytes((body + rng.choice(["", newline])).encode())
        expected = scope["rp_read"](str(source), "csv", columns, ["", "NA"]).collect()
        for block in (1, 7, 64, 1 << 20):
            scope["RP_BLOCK"] = block
            scope["rp_spool"](str(source), "csv", columns, ["", "NA"], str(target))
            spooled = scope["rp_present_floats"](pl.scan_ipc(target.read_bytes())).collect()
            assert spooled.equals(expected), (seed, block)
print("spooled CSV files agree with whole reads")
