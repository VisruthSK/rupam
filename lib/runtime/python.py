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


class RupamError(Exception):
    def __init__(self, code, message=None):
        if message is not None:
            self.__class__ = rp_kind(code)
        super().__init__(code if message is None else message)


rp_kinds = {}


def rp_kind(code):
    return rp_kinds.setdefault(code, type(code, (RupamError,), {"code": code}))


def rp_date_range_error():
    raise RupamError(
        "dialect-capability", "Dates are limited to 0001-01-01 to 9999-12-31"
    ) from None


def rp_assertion(message):
    raise RupamError("assertion-failed", message)


def rp_unparsed(expected):
    raise RupamError("parse-failure", f"Text is not {expected}")


def rp_outside_domain(message):
    raise RupamError("refinement-required", message)


def rp_domain(x, broken, message):
    if broken(x):
        rp_outside_domain(message)
    return x


def rp_power(a, b, message):
    if (a < 0 and b != math.floor(b)) or (a == 0 and b < 0):
        rp_outside_domain(message)
    return a**b


def rp_parsed(value, expected):
    if value is None:
        rp_unparsed(expected)
    return value


def rp_beyond_int():
    raise RupamError(
        "conversion-range", "Int() was given a value outside the Int range"
    )


def rp_whole(x):
    if abs(x) >= 2**53:
        rp_beyond_int()
    return int(x)


def rp_dated(compute, date, change):
    try:
        return compute(date, change)
    except (OverflowError, ValueError):
        rp_date_range_error()


def rp_add_months(date, months):
    year, month = divmod(date.year * 12 + date.month - 1 + months, 12)
    last = calendar.monthrange(year, month + 1)[1]
    return date.replace(year=year, month=month + 1, day=min(date.day, last))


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


rp_hidden = {
    *range(0x20),
    *range(0x7F, 0xA0),
    0xAD,
    0x061C,
    0x200B,
    0x200E,
    0x200F,
    *range(0x2028, 0x202F),
    0x2060,
    *range(0x2066, 0x206A),
    0xFEFF,
    0xE0001,
    *range(0xE0020, 0xE0080),
}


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
    if ord(c) in rp_hidden:
        return f"\\u{{{ord(c):x}}}"
    return c


def rp_quote(text):
    return '"' + "".join(map(rp_escape, text)) + '"'


def rp_float(value, digits=17):
    if digits == 17 or not math.isfinite(value):
        return repr(value)
    mantissa, exponent = format(value, f".{digits - 1}e").split("e")
    mantissa = mantissa.rstrip("0").rstrip(".") if "." in mantissa else mantissa
    power = int(exponent)
    if power < -4 or power >= 16:
        return mantissa + "e" + exponent
    sign = "-" if mantissa.startswith("-") else ""
    significant = mantissa.lstrip("-").replace(".", "")
    point = power + 1
    if point <= 0:
        return sign + "0." + "0" * -point + significant
    whole = significant[:point].ljust(point, "0")
    return sign + whole + "." + (significant[point:] or "0")


class rp_variant(tuple):
    def __new__(cls, values, shapes):
        value = super().__new__(cls, values)
        value.shapes = shapes
        return value


def rp_dynamic(v, digits=17):
    if isinstance(v, bool):
        return "TRUE" if v else "FALSE"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        return rp_float(v, digits)
    if isinstance(v, str):
        return rp_quote(v)
    if v is None:
        return "None"
    if isinstance(v, rp_variant):
        tag, args = v[0], v[1:]
        if not args:
            return tag
        fields = zip(args, json.loads(v.shapes), strict=True)
        return tag + "(" + ", ".join(rp_format(x, s, digits) for x, s in fields) + ")"
    if isinstance(v, tuple):
        return "(" + ", ".join(rp_dynamic(x, digits) for x in v) + ")"
    if isinstance(v, list):
        return "[" + ", ".join(rp_dynamic(x, digits) for x in v) + "]"
    if isinstance(v, dict):
        fields = ", ".join(f"{k} = {rp_dynamic(x, digits)}" for k, x in v.items())
        return "{" + fields + "}"
    if callable(v):
        return "<function>"
    return str(v)


def rp_format(v, shape, digits=17):
    if shape == "int":
        return str(v)
    if shape == "float":
        return rp_float(v, digits)
    if shape == "bool":
        return "TRUE" if v else "FALSE"
    if shape == "string":
        return rp_quote(v)
    if shape == "enum":
        return v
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
        return rp_dynamic(v, digits)
    kind = shape[0]
    if kind == "list":
        return "[" + ", ".join(rp_format(x, shape[1], digits) for x in v) + "]"
    if kind == "option":
        return "None" if v is None else rp_format(v, shape[1], digits)
    if kind == "newtype":
        return f"{shape[1]}({rp_format(v, shape[2], digits)})"
    if kind == "tuple":
        return (
            "(" + ", ".join(rp_format(x, s, digits) for x, s in zip(v, shape[1:])) + ")"
        )
    if kind == "record":
        return (
            "{"
            + ", ".join(
                f"{(label or [name])[0]} = {rp_format(v[name], s, digits)}"
                for name, s, *label in shape[1]
            )
            + "}"
        )
    return rp_dynamic(v, digits)


def rp_each(f, *vectors):
    if len({len(v) for v in vectors}) > 1:
        raise RupamError(
            "length-mismatch",
            "cannot combine vectors of different lengths: they have "
            + " and ".join(str(n) for n in sorted({len(v) for v in vectors}))
            + " items",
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


def rp_present_vector(xs):
    if None in xs:
        raise RupamError(
            "missing-under-error", "A reduction met a missing value and missing = error"
        )
    return xs


def rp_prefix_input(xs, policy, integer):
    if policy == "error":
        rp_present_vector(xs)
    read = xs[: xs.index(None)] if policy == "keep" and None in xs else xs
    if integer:
        rp_int(sum(abs(x) for x in read if x is not None))
    else:
        total = 0.0
        for x in read:
            if x is not None:
                total = rp_real(total + x)
    return xs


def rp_mean(xs):
    middle = sum(xs) / len(xs)
    return middle + sum(x - middle for x in xs) / len(xs)


def rp_vreduce(kind, policy, xs):
    present = [v for v in xs if v is not None]
    if policy == "error" and len(present) < len(xs):
        raise RupamError(
            "missing-under-error", "A reduction met a missing value and missing = error"
        )
    if (
        policy == "keep"
        and kind not in ("n_distinct", "first", "last", "any", "all")
        and len(present) < len(xs)
    ):
        return None
    kept = xs if policy == "keep" else present
    if kind in ("any", "all"):
        decisive = kind == "any"
        if decisive in kept:
            return decisive
        return None if None in kept else not decisive
    if kind in ("first", "last"):
        return (kept[0] if kind == "first" else kept[-1]) if kept else None
    if kind == "n_distinct":
        try:
            return len(dict.fromkeys(kept))
        except TypeError:
            return sum(value not in kept[:place] for place, value in enumerate(kept))
    if not present or (kind in ("var", "sd") and len(present) < 2):
        return None
    if kind == "int_sum":
        rp_int(sum(map(abs, present)))
        return sum(present)
    if kind == "sum":
        return rp_real(sum(present))
    if kind == "prod":
        return rp_real(math.prod(map(float, present)))
    if kind in ("min", "max"):
        return min(present) if kind == "min" else max(present)
    floats = [float(v) for v in present]
    if kind == "mean":
        return rp_real(rp_mean(floats))
    if kind == "median":
        s = sorted(floats)
        n = len(s)
        return s[n // 2] if n % 2 else (s[n // 2 - 1] + s[n // 2]) / 2
    for _ in range(2):
        mean = rp_mean(floats)
        floats = [v - mean for v in floats]
    variance = sum(v * v for v in floats) / (len(floats) - 1)
    rp_real(variance)
    return variance if kind == "var" else math.sqrt(variance)
