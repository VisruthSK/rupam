import polars as pl


def rp_scalar_date(expr):
    date = pl.select(expr).to_series()
    year = date.dt.year().item()
    if year is not None and not datetime.MINYEAR <= year <= datetime.MAXYEAR:
        rp_date_range_error()
    return date.item()


def rp_inherited(frame):
    return getattr(frame, "_rp_checks", [])


def rp_check_input(apply, witness):
    def stage(frame, checks):
        frame = frame.cache()
        checks.append(witness(frame).select(pl.all().null_count()))
        return apply(frame)

    return stage


def rp_check_output(apply, witness):
    def stage(frame, checks):
        frame = apply(frame).cache()
        checks.append(witness(frame).select(pl.all().null_count()))
        return frame

    return stage


def rp_unchecked(apply):
    return lambda frame, checks: apply(frame)


def rp_staged(frame, stages):
    checks = list(rp_inherited(frame))
    for stage in stages:
        frame = stage(frame, checks)
    frame._rp_checks = checks
    return frame


def rp_joined(left, right, join):
    frame = join(left, right)
    frame._rp_checks = rp_inherited(left) + rp_inherited(right)
    return frame


def rp_collect(frame):
    checks = rp_inherited(frame)
    try:
        return pl.collect_all([frame, *checks])[0]
    except Exception:
        for check in checks:
            check.collect()
        raise


def rp_result(frame, path):
    data = rp_collect(frame)
    data.write_ipc(
        path, compression="uncompressed", compat_level=pl.CompatLevel.oldest()
    )
    return data.height


def rp_int_column(series):
    if (series.abs() >= 2**53).any():
        raise RupamError("arithmetic-overflow", "Arithmetic overflow: Int out of range")
    return series.cast(pl.Int64)


def rp_whole_column(series):
    if (series.abs() >= 2**53).any():
        rp_beyond_int()
    return series.cast(pl.Int64)


def rp_parsed_column(columns, expected):
    text, values = columns
    if (text.is_not_null() & values.is_null()).any():
        rp_unparsed(expected)
    return values


def rp_date_column(series):
    if not series.dt.year().is_between(datetime.MINYEAR, datetime.MAXYEAR).all():
        rp_date_range_error()
    return series


def rp_finite(series):
    if (series.is_infinite() | series.is_nan()).any():
        raise RupamError(
            "arithmetic-overflow", "Arithmetic overflow: a result is not finite"
        )
    return series


def rp_covered(left, right, key, kind):
    sides = {"left": [(left, right)], "right": [(right, left)]}.get(
        kind, [(left, right), (right, left)]
    )
    for rows, other in sides:
        if (
            rows.join(other, on=key, how="anti", nulls_equal=False)
            .select(pl.len())
            .collect()
            .item()
        ):
            raise RupamError(
                "join-keys",
                f"{kind}_join with unmatched = error found rows with no match on {key}",
            )
    return left


def rp_relationship(left, right, key, relationship):
    def repeats(rows, other):
        return (
            rows.join(other.select(key).unique(), on=key, how="semi", nulls_equal=False)
            .select(pl.col(key).is_duplicated().any())
            .collect()
            .item()
        )

    once_per_left = relationship in ("one_to_one", "many_to_one")
    once_per_right = relationship in ("one_to_one", "one_to_many")
    if (once_per_left and repeats(right, left)) or (
        once_per_right and repeats(left, right)
    ):
        raise RupamError(
            "join-relationship",
            f"Rows match more than once on {key}, which relationship = {relationship} does not allow",
        )
    return left


def rp_assert_key(frame, columns):
    if (
        frame.select(pl.any_horizontal(pl.col(columns).is_null().any()))
        .collect()
        .item()
    ):
        raise RupamError(
            "not-a-key", f"{', '.join(columns)} is not a key: some rows are missing it"
        )
    if frame.select(pl.struct(columns).is_duplicated().any()).collect().item():
        raise RupamError(
            "not-a-key", f"{', '.join(columns)} is not a key: some rows repeat it"
        )
    return frame


def rp_assert_present(frame, columns):
    if (
        frame.select(pl.any_horizontal(pl.col(columns).is_null().any()))
        .collect()
        .item()
    ):
        raise RupamError(
            "missing-under-error",
            f"Some rows are missing {', '.join(columns)} and missing = error",
        )
    return frame


def rp_assert_cutoff(frame, place, count, columns):
    edge = frame.filter(pl.col(place).is_in([count, count + 1]))
    if edge.select(pl.struct(columns).is_duplicated().any()).collect().item():
        raise RupamError(
            "unordered-slice",
            f"Rows tie on {', '.join(columns)} where the slice ends, so which to keep is "
            "not decided. Break the tie with order_by =, or keep them all with ties = keep",
        )
    return frame


def rp_assert_total(frame, columns):
    if frame.select(pl.struct(columns).is_duplicated().any()).collect().item():
        raise RupamError(
            "unordered-slice",
            f"Some rows tie on {', '.join(columns)}, so their order is not decided. "
            "Add columns to the sort until no two rows tie",
        )
    return frame


def rp_present(series):
    if series.null_count() > 0:
        raise RupamError(
            "missing-under-error", "A condition is missing and missing = error"
        )
    return series


def rp_complete(series):
    if series.null_count() > 0:
        raise RupamError(
            "missing-under-error", "A reduction met a missing value and missing = error"
        )
    return series


def rp_pivot_keys(data, ids, key, labels):
    unexpected, repeated = (
        data.select(
            (pl.col(key).is_null() | ~pl.col(key).is_in(labels)).any(),
            pl.struct([*ids, key]).is_duplicated().any(),
        )
        .collect()
        .row(0)
    )
    if unexpected:
        raise RupamError("pivot-shape", "A pivot key is not one of the levels")
    if repeated:
        raise RupamError("duplicate-pivot-cell", "Two rows produce the same pivot cell")
    return data
