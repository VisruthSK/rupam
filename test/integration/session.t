Session values retain the precision of nested floats.

  $ for target in python-polars r-tidypolars; do
  >   printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"submit","params":{"revision":0,"source":"(1.0 / 3.0, 0.1 + 0.2)"}}' | rupam session --target "$target"
  > done
  {"jsonrpc":"2.0","id":1,"result":{"revision":1,"value":[{"kind":"value","value":"(0.3333333333333333, 0.30000000000000004)","type":"(Float, Float)"}]}}
  {"jsonrpc":"2.0","id":1,"result":{"revision":1,"value":[{"kind":"value","value":"(0.3333333333333333, 0.30000000000000004)","type":"(Float, Float)"}]}}

Switching target never replays writes, and :save writes the accepted analysis.

  $ cp ../../examples/orders.parquet ../../examples/data-dict.yaml .
  $ printf 'import contract p"data-dict.yaml" as shop\nsmall := load(shop.orders) |> select(region) |> arrange(region)\nsmall |> write_parquet(p"out.parquet")\n' > a.rp
  $ (i=0; until rm out.parquet 2>/dev/null || [ $i -ge 1200 ]; do sleep 0.1; i=$((i+1)); done; printf ':language python\n:target\nsmall\nn := 1 + 1\n:undo\n:bindings\n:save b.rp\n:quit\n') | rupam repl --target r-tidypolars a.rp
  python-polars
  python-polars
  4 rows × 1 column, ordered by (region asc)
     region  
     <String>
  1  North   
  2  North   
  3  South   
  4  South   
  n : Int
  shop : contract
  small : table
  Saved b.rp
  $ test -e out.parquet || echo "no out.parquet"
  no out.parquet
  $ cat b.rp
  import contract p"data-dict.yaml" as shop
  
  small := load(shop.orders) |>
    select(region) |>
    arrange(region)
  
  small |> write_parquet(p"out.parquet")
  $ rupam --version | cut -d+ -f1
  0.0.0-dev

The session protocol reports a page's ordering as its sort keys, or null when unordered.

  $ printf 'import contract p"data-dict.yaml" as shop\nwide := load(shop.orders) |> arrange(desc(region))\nsorted := wide |> select(region)\nprojected := wide |> select(area := region)\nloose := load(shop.orders) |> select(region)\n' > c.rp
  $ printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"preview","params":{"source":"projected","offset":0,"limit":1}}' '{"jsonrpc":"2.0","id":2,"method":"preview","params":{"source":"loose","offset":0,"limit":1}}' | rupam session --target python-polars c.rp
  {"jsonrpc":"2.0","id":1,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[{"column":"area","direction":"desc"}],"columns":[{"name":"area","type":"String","cells":["South"]}]}}}
  {"jsonrpc":"2.0","id":2,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":null,"columns":[{"name":"region","type":"String","cells":["North"]}]}}}

Visible directions survive a bound table and a rename. A computed or removed
leading sort key leaves ordering information without a visible column prefix.

  $ cat >> c.rp <<'RP'
  > renamed := sorted |> rename(zone := region)
  > computed := loose |> arrange(desc(str_length(region)), region)
  > removed := loose |> mutate(n := 1) |> arrange(region, n) |> select(n)
  > RP
  $ printf '%s\n' '{"jsonrpc":"2.0","id":3,"method":"preview","params":{"source":"renamed","offset":0,"limit":1}}' '{"jsonrpc":"2.0","id":4,"method":"preview","params":{"source":"computed","offset":0,"limit":1}}' '{"jsonrpc":"2.0","id":5,"method":"preview","params":{"source":"removed","offset":0,"limit":1}}' | rupam session --target python-polars c.rp
  {"jsonrpc":"2.0","id":3,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[{"column":"zone","direction":"desc"}],"columns":[{"name":"zone","type":"String","cells":["South"]}]}}}
  {"jsonrpc":"2.0","id":4,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[],"columns":[{"name":"region","type":"String","cells":["North"]}]}}}
  {"jsonrpc":"2.0","id":5,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[],"columns":[{"name":"n","type":"Int","cells":["1"]}]}}}
