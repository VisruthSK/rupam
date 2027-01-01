A pivot without levels takes its columns from the data. Checking and compiling
never run the analysis, so they need the levels `rupam lock` commits.

  $ touch .here
  $ printf 'id,k,v\n1,B,10\n1,A,20\n2,A,30\n' > long.csv
  $ cat > wide.rp <<EOF
  > long := read_csv(p"long.csv", schema = {id: Int, k: String, v: Int})
  > wide := long |> pivot_wider(names_from = k, values_from = v)
  > write_parquet(wide, p"wide.parquet")
  > EOF
  $ rupam check wide.rp
  wide.rp:2:1  pending-schema
    The columns of this pivot are the values of k, which are not known until the analysis runs. Run it in a session, or run rupam lock to commit them. To fix them in the source, write levels =
  [123]
  $ rupam compile --target python-polars wide.rp
  wide.rp:2:1  pending-schema
    The columns of this pivot are the values of k, which are not known until the analysis runs. Run it in a session, or run rupam lock to commit them. To fix them in the source, write levels =
  [123]
  $ rupam lock --target python-polars wide.rp
  long.csv
    id  Int
    k  String
    v  Int
  wide: columns from k
    A, B
  Locked wide.rp for python-polars: 1 input
  $ grep -A1 pivots rupam.lock
        "pivots": [
          { "binding": "wide", "names_from": "k", "levels": [ "A", "B" ] }
  $ rupam check wide.rp
  $ rupam compile --target python-polars wide.rp | grep on_columns
      .pivot("k", on_columns=["A", "B"], index=["id"], values="v")

New data makes the lock stale. Locking again finds the new level.

  $ printf '3,C,1\n' >> long.csv
  $ rupam compile --target python-polars wide.rp
  stale-lock
    long.csv changed since rupam lock. Run rupam lock wide.rp, then compile again.
  [123]
  $ rupam lock --target python-polars wide.rp | grep -A1 columns
  wide: columns from k
    A, B, C
  $ rupam compile --target python-polars wide.rp | grep on_columns
      .pivot("k", on_columns=["A", "B", "C"], index=["id"], values="v")
