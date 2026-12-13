import calendar
import datetime
import functools
import io
import itertools
import json
import math
import os
import pathlib
import re
import statistics
import sys

for stream in (sys.stdout, sys.stderr):
    if isinstance(stream, io.TextIOWrapper):
        stream.reconfigure(encoding="utf-8")


class RupamError(Exception):
    def __init__(self, code, message=None):
        if message is not None:
            self.__class__ = rp_kind(code)
        super().__init__(code if message is None else message)


rp_kinds = {}


def rp_kind(code):
    return rp_kinds.setdefault(code, type(code, (RupamError,), {"code": code}))


def rp_int(x):
    if abs(x) >= 2**53:
        raise RupamError("arithmetic-overflow", "Arithmetic overflow: Int out of range")
    return x


def rp_real(x):
    if math.isinf(x) or math.isnan(x):
        raise RupamError(
            "arithmetic-overflow", "Arithmetic overflow: a result is not finite"
        )
    return x


def rp_escape(c):
    escapes = {
        "\\": "\\\\",
        '"': '\\"',
        "\n": "\\n",
        "\t": "\\t",
        "\r": "\\r",
    }
    if c in escapes:
        return escapes[c]
    if ord(c) < 0x20 or ord(c) == 0x7F:
        return f"\\u{{{ord(c):x}}}"
    return c


def rp_quote(text):
    return '"' + "".join(map(rp_escape, text)) + '"'


def rp_dynamic(v):
    if isinstance(v, bool):
        return "TRUE" if v else "FALSE"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        return repr(v)
    if isinstance(v, str):
        return rp_quote(v)
    if v is None:
        return "None"
    if isinstance(v, tuple) and v and isinstance(v[0], str) and v[0][:1].isupper():
        tag, args = v[0], v[1:]
        return tag if not args else tag + "(" + ", ".join(map(rp_dynamic, args)) + ")"
    if isinstance(v, tuple):
        return "(" + ", ".join(map(rp_dynamic, v)) + ")"
    if isinstance(v, list):
        return "[" + ", ".join(map(rp_dynamic, v)) + "]"
    if isinstance(v, dict):
        return "{" + ", ".join(f"{k} = {rp_dynamic(x)}" for k, x in v.items()) + "}"
    if callable(v):
        return "<function>"
    return str(v)


def rp_format(v, shape):
    if shape == "int":
        return str(v)
    if shape == "float":
        return repr(v)
    if shape == "bool":
        return "TRUE" if v else "FALSE"
    if shape == "string":
        return rp_quote(v)
    if shape == "date":
        return 'd"' + v.isoformat() + '"'
    if shape == "time":
        return 't"' + v.isoformat() + '"'
    if shape == "regex":
        return 'r"' + v + '"'
    if shape == "duration":
        return f"days({v.days})"
    if shape == "period":
        return f"months({v})"
    if shape == "function":
        return "<function>"
    if isinstance(shape, str):
        return rp_dynamic(v)
    kind = shape[0]
    if kind == "list":
        return "[" + ", ".join(rp_format(x, shape[1]) for x in v) + "]"
    if kind == "option":
        return "None" if v is None else rp_format(v, shape[1])
    if kind == "tuple":
        return "(" + ", ".join(rp_format(x, s) for x, s in zip(v, shape[1:])) + ")"
    if kind == "record":
        return (
            "{"
            + ", ".join(f"{name} = {rp_format(v[name], s)}" for name, s in shape[1])
            + "}"
        )
    return rp_dynamic(v)


def rp_show(value, shape):
    return rp_format(value, json.loads(shape))


def rp_each(f, *vectors):
    if len({len(v) for v in vectors}) > 1:
        raise RupamError(
            "length-mismatch",
            "Vectors of different lengths do not combine; no recycling",
        )
    return [f(*values) for values in zip(*vectors)]


def rp_seq(first, last, step=1):
    if step == 0:
        raise ValueError("seq needs a nonzero step")
    out = []
    v = first
    while (step > 0 and v <= last) or (step < 0 and v >= last):
        out.append(v)
        v = first + len(out) * step
    return out


def rp_element(x, i):
    n = len(x)
    i = n if i is None else i
    if i < 1 or i > n:
        raise IndexError(f"index {i} is outside 1..{n}")
    return x[i - 1]


def rp_slice(x, a, b):
    n = len(x)
    a = 1 if a is None else a
    b = n if b is None else b
    if a < 1 or b > n:
        raise IndexError(f"slice {a}..={b} is outside 1..{n}")
    return x[a - 1 : b]


def rp_vreduce(kind, policy, xs):
    present = [v for v in xs if v is not None]
    if policy == "error" and len(present) < len(xs):
        raise RupamError(
            "missing-under-error", "A reduction met a missing value and missing = error"
        )
    if (
        policy == "keep"
        and kind not in ("n_distinct", "first", "last")
        and len(present) < len(xs)
    ):
        return None
    kept = xs if policy == "keep" else present
    if kind in ("first", "last"):
        return (kept[0] if kind == "first" else kept[-1]) if kept else None
    if kind == "n_distinct":
        return len(dict.fromkeys(kept))
    if not present or (kind in ("var", "sd") and len(present) < 2):
        return None
    if kind == "int_sum":
        rp_int(sum(map(abs, present)))
    if kind in ("sum", "int_sum"):
        return sum(present)
    if kind in ("min", "max"):
        return min(present) if kind == "min" else max(present)
    floats = [float(v) for v in present]
    mean = sum(floats) / len(floats)
    if kind == "mean":
        return mean
    if kind == "median":
        s = sorted(floats)
        n = len(s)
        return s[n // 2] if n % 2 else (s[n // 2 - 1] + s[n // 2]) / 2
    variance = sum((v - mean) ** 2 for v in floats) / (len(floats) - 1)
    return variance if kind == "var" else math.sqrt(variance)


def rp_clean(path):
    return pathlib.Path(os.path.abspath(path)).as_posix()


def rp_root():
    root = os.environ.get("RUPAM_ROOT")
    if root:
        return rp_clean(root)
    start = rp_clean(os.getcwd())
    directory = start
    while True:
        if os.path.exists(os.path.join(directory, "rupam.toml")):
            return directory
        parent = os.path.dirname(directory)
        if parent == directory:
            return start
        directory = parent


def rp_path(path):
    return rp_clean(os.path.join(rp_root(), path))


def rp_absolute(path):
    return rp_path(path)
