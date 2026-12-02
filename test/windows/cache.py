import sys
from pathlib import Path

scope = {}
for path in sys.argv[1:]:
    exec(Path(path).read_text(encoding="utf-8"), scope)

pl = scope["pl"]
builds = {}


def table(name, rows):
    def build():
        builds[name] = builds.get(name, 0) + 1
        return pl.LazyFrame({"x": range(rows)}, schema={"x": pl.Int64})

    return build


size = pl.DataFrame({"x": range(100_000)}, schema={"x": pl.Int64}).estimated_size()
scope["rp_cache_bytes"] = 3 * size + size // 2
hold, use = scope["rp_hold"], scope["rp_use"]

hold("penguins", table("penguins", 100_000), True)
for i in range(500):
    hold(f"t{i}", table(f"t{i}", 100_000), True)
    assert use("penguins").select(pl.len()).collect().item() == 100_000
assert builds["penguins"] == 1, builds["penguins"]
resident = [name for name, entry in scope["rp_entries"].items() if entry.data is not None]
assert len(resident) == 3 and "penguins" in resident, resident

assert use("t0").select(pl.len()).collect().item() == 100_000
assert builds["t0"] == 2

hold("lazy", table("lazy", 10), False)
assert scope["rp_entries"]["lazy"].data is None
use("lazy")
use("lazy")
assert builds["lazy"] == 2

scope["rp_forget"]("penguins")
assert "penguins" not in scope["rp_entries"]
print("the session cache keeps what is used and evicts the least recently used")
