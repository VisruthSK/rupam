Switching target never replays writes, and :save writes the accepted analysis.

  $ cp ../../examples/orders.parquet ../../examples/data-dict.yaml .
  $ printf 'import contract "data-dict.yaml" as shop\nsmall := load(shop.orders) |> select(region) |> arrange(region)\nsmall |> write_parquet("out.parquet")\n' > a.rp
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
  import contract "data-dict.yaml" as shop
  
  small := load(shop.orders) |>
    select(region) |>
    arrange(region)
  
  small |> write_parquet("out.parquet")
  $ rupam --version | cut -d+ -f1
  0.0.0-dev

The session protocol reports a page's ordering as its sort keys, or null when unordered.

  $ printf 'import contract "data-dict.yaml" as shop\nsorted := load(shop.orders) |> select(region) |> arrange(desc(region))\nloose := load(shop.orders) |> select(region)\n' > c.rp
  $ printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"preview","params":{"source":"sorted","offset":0,"limit":1}}' '{"jsonrpc":"2.0","id":2,"method":"preview","params":{"source":"loose","offset":0,"limit":1}}' | rupam session --target python-polars c.rp
  {"jsonrpc":"2.0","id":1,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":[{"column":"region","direction":"desc"}],"columns":[{"name":"region","type":"String","cells":["South"]}]}}}
  {"jsonrpc":"2.0","id":2,"result":{"revision":1,"value":{"total":4,"offset":0,"ordering":null,"columns":[{"name":"region","type":"String","cells":["North"]}]}}}
