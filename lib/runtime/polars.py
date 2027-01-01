import polars as pl


def rp_scalar_date(expr):
    date = pl.select(expr).to_series()
    year = date.dt.year().item()
    if year is not None and not datetime.MINYEAR <= year <= datetime.MAXYEAR:
        rp_date_range_error()
    return date.item()


def rp_inherited(frame):
    return getattr(frame, "_rp_checks", [])


def rp_checked(apply, by, conditions):
    names = [f".check{i}" for i in range(len(conditions))]
    flags = [flag.alias(name) for (flag, _), name in zip(conditions, names)]
    failures = [failure for _, failure in conditions]

    def stage(frame, checks):
        frame = frame.cache()
        flagged = (
            frame.group_by(by).agg(flags).select(pl.col(names).any())
            if by
            else frame.select(flags)
        )
        checks.append((flagged, failures))
        return apply(frame)

    return stage


rp_reports = []


def rp_validate(stage, conditions):
    state = {"told": False}
    counts = [
        count.alias(f"{name}{i}")
        for i, (_, condition) in enumerate(conditions)
        for name, count in (
            ("passed", condition.sum()),
            ("failed", (~condition).sum()),
            ("unknown", condition.is_null().sum()),
        )
    ]

    def report(row):
        if not state["told"]:
            found = [
                {"check": check, "passed": passed, "failed": failed, "unknown": unknown}
                for (check, _), passed, failed, unknown in zip(
                    conditions, row[::3], row[1::3], row[2::3]
                )
            ]
            rp_reports.append((state, found))

    def validated(frame, checks):
        frame = stage(frame, checks).cache()
        checks.append((frame.select(counts), report))
        return frame

    return validated


def rp_unchecked(apply):
    return lambda frame, checks: apply(frame)


def rp_staged(frame, stages):
    checks = list(rp_inherited(frame))
    for stage in stages:
        frame = stage(frame, checks)
    frame._rp_checks = checks
    return frame


def rp_joined(left, right, keys, covered, relationship, join):
    checks = rp_inherited(left) + rp_inherited(right)
    if covered or relationship:
        left, right = left.cache(), right.cache()
        checks += rp_covered(left, right, keys, covered) if covered else []
        checks += rp_relationship(left, right, keys, relationship)
    frame = join(left, right)
    frame._rp_checks = checks
    return frame


def rp_bound(frames):
    frame = pl.concat(frames, how="diagonal_relaxed")
    frame._rp_checks = [check for each in frames for check in rp_inherited(each)]
    return frame


def rp_raise(flagged, failures):
    if callable(failures):
        failures(flagged.row(0))
        return
    for broken, failure in zip(flagged.row(0), failures):
        if broken:
            failure()


def rp_collect(frame):
    checks = rp_inherited(frame)
    try:
        data, *flagged = pl.collect_all([frame, *(flags for flags, _ in checks)])
    except Exception:
        for flags, failures in checks:
            rp_raise(flags.collect(), failures)
        raise
    for flags, (_, failures) in zip(flagged, checks):
        rp_raise(flags, failures)
    return data


def rp_result(frame, path):
    data = rp_collect(frame)
    data.with_columns(pl.selectors.enum().cast(pl.String)).write_ipc(
        path, compression="uncompressed", compat_level=pl.CompatLevel.oldest()
    )
    return data.height


def rp_overflow():
    raise RupamError("arithmetic-overflow", "Arithmetic overflow: Int out of range")


def rp_not_finite():
    raise RupamError(
        "arithmetic-overflow", "Arithmetic overflow: a result is not finite"
    )


def rp_assertion(message):
    raise RupamError("assertion-failed", message)


def rp_condition_missing():
    raise RupamError(
        "missing-under-error", "A condition is missing and missing = error"
    )


def rp_value_missing():
    raise RupamError(
        "missing-under-error", "A reduction met a missing value and missing = error"
    )


def rp_error(code, message):
    def failure():
        raise RupamError(code, message)

    return failure


def rp_covered(left, right, keys, kind):
    sides = {"left": [(left, right)], "right": [(right, left)]}.get(
        kind, [(left, right), (right, left)]
    )
    failure = rp_error(
        "join-keys",
        f"{kind}_join with unmatched = error found rows with no match on {', '.join(keys)}",
    )
    return [
        (
            rows.join(other, on=keys, how="anti", nulls_equal=False).select(
                pl.len() > 0
            ),
            [failure],
        )
        for rows, other in sides
    ]


def rp_relationship(left, right, keys, relationship):
    failure = rp_error(
        "join-relationship",
        f"Rows match more than once on {', '.join(keys)}, which relationship = {relationship} does not allow",
    )

    def once(rows, other):
        matched = rows.join(
            other.select(keys).unique(), on=keys, how="semi", nulls_equal=False
        )
        repeated = pl.col(keys[0]) if len(keys) == 1 else pl.struct(keys)
        return matched.select(repeated.is_duplicated().any()), [failure]

    checks = []
    if relationship in ("one_to_one", "many_to_one"):
        checks.append(once(right, left))
    if relationship in ("one_to_one", "one_to_many"):
        checks.append(once(left, right))
    return checks


def rp_asserted(flags, failures, apply=lambda frame: frame):
    def stage(frame, checks):
        frame = frame.cache()
        checks.append((flags(frame), failures))
        return apply(frame)

    return stage


def rp_assert_key(columns):
    named = ", ".join(columns)
    return rp_asserted(
        lambda frame: frame.select(
            missing=pl.any_horizontal(pl.col(columns).is_null().any()),
            repeated=pl.struct(columns).is_duplicated().any(),
        ),
        [
            rp_error("not-a-key", f"{named} is not a key: some rows are missing it"),
            rp_error("not-a-key", f"{named} is not a key: some rows repeat it"),
        ],
    )


def rp_assert_present(columns):
    return rp_asserted(
        lambda frame: frame.select(pl.any_horizontal(pl.col(columns).is_null().any())),
        [
            rp_error(
                "missing-under-error",
                f"Some rows are missing {', '.join(columns)} and missing = error",
            )
        ],
    )


def rp_assert_cutoff(place, count, columns):
    return rp_asserted(
        lambda frame: frame.filter(pl.col(place).is_in([count, count + 1])).select(
            pl.struct(columns).is_duplicated().any()
        ),
        [
            rp_error(
                "unordered-slice",
                f"Rows tie on {', '.join(columns)} where the slice ends, so which to keep is "
                "not decided. Break the tie with order_by =, or keep them all with ties = keep",
            )
        ],
    )


def rp_assert_total(columns):
    return rp_asserted(
        lambda frame: frame.select(pl.struct(columns).is_duplicated().any()),
        [
            rp_error(
                "unordered-slice",
                f"Some rows tie on {', '.join(columns)}, so their order is not decided. "
                "Add columns to the sort until no two rows tie",
            )
        ],
    )


def rp_assert_aligned(columns):
    sizes = [pl.col(column).list.len() for column in columns]
    apart = pl.any_horizontal(size.ne_missing(sizes[0]) for size in sizes[1:])

    def report(row):
        broken, *found = row
        if broken:
            held = [
                f"{'a missing vector' if size is None else size} in {column}"
                for column, size in zip(columns, found)
            ]
            raise RupamError(
                "length-mismatch",
                f"unnest takes the items of {', '.join(columns)} in pairs, but one row holds "
                f"{' and '.join(held)}. Make the vectors the same length, or unnest the "
                "columns in separate steps to combine every item with every other",
            )

    return rp_asserted(
        lambda frame: frame.select(
            apart.any().alias(".apart"), *(size.filter(apart).first() for size in sizes)
        ),
        report,
    )


def rp_pivot_keys(apply, ids, key, labels):
    return rp_asserted(
        lambda frame: frame.select(
            unexpected=(pl.col(key).is_null() | ~pl.col(key).is_in(labels)).any(),
            repeated=pl.struct([*ids, key]).is_duplicated().any(),
        ),
        [
            rp_error("pivot-shape", "A pivot key is not one of the levels"),
            rp_error("duplicate-pivot-cell", "Two rows produce the same pivot cell"),
        ],
        apply,
    )
