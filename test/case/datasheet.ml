open Rupam_case

let introduction =
  "# B2T2 datasheet\n\n\
   The [Brown Benchmark for Table Types](https://github.com/brownplt/B2T2) at commit\n\
   [`eeebf5d`](https://github.com/brownplt/B2T2/tree/eeebf5db7a5c1dbf1893b622ff7fffd63d5c3286).\n\
   This page is generated from the fixtures in `test/conformance`, one or more for\n\
   each item; `scripts/dev promote` updates it, and `scripts/dev b2t2 --targets`\n\
   runs the suite. Expected results come from the benchmark's definitions.\n\n\
   An item is **supported** when all of its fixtures pass on the reference\n\
   evaluator, r-dplyr, r-tidypolars and python-polars, which CI checks. A\n\
   **pending** item is written as it should read, with the reason it does not run\n\
   yet. Where the reason is a missing construct, its spelling is a proposal.\n\n\
   The rows of a Rupam table have no position, so operations that use one are\n\
   written with a key or an explicit order.\n"
;;

let attribution =
  "\n\
   ## Attribution\n\n\
   The tables and expected results come from B2T2, Copyright (c) 2022 Brown\n\
   University PLT, under the [MIT License](../test/conformance/data/LICENSE-B2T2).\n\
   The benchmark is described in Kuang-Chen Lu, Ben Greenman and Shriram\n\
   Krishnamurthi, \"Types for Tables: A Language Design Benchmark\", *The Art,\n\
   Science, and Engineering of Programming* 6(2), 2022,\n\
   [doi:10.22152/programming-journal.org/2022/6/8](https://doi.org/10.22152/programming-journal.org/2022/6/8).\n"
;;

let within part items = List.filter (fun (i : B2t2.item) -> i.part = part) items

let summary items =
  let row name items =
    let count standing = B2t2.count ~failed:(fun _ -> false) standing items in
    Printf.sprintf
      "| %s | %d | %d | %d |\n"
      name
      (count Passing)
      (count Pending)
      (List.length items)
  in
  "\n| Section | Supported | Pending | Total |\n| --- | --- | --- | --- |\n"
  ^ String.concat
      ""
      (List.map (fun part -> row (B2t2.heading part) (within part items)) B2t2.parts)
  ^ row "All" items
;;

let row (item : B2t2.item) ((c : Case.t), (d : Case.description)) =
  let status, outcome =
    match c.status, c.reason with
    | Pending, Some reason -> "pending", d.expected ^ ". Pending: " ^ reason
    | _ -> "supported", d.expected
  in
  Printf.sprintf
    "| %s | [%s](../test/conformance/%s.toml) | %s | %s |\n"
    item.name
    (Case.cell d.program)
    c.id
    (Case.cell outcome)
    status
;;

let page items =
  let part part =
    Printf.sprintf
      "\n## %s\n\n| Item | Program | Result | Status |\n| --- | --- | --- | --- |\n"
      (B2t2.heading part)
    ^ String.concat
        ""
        (List.concat_map
           (fun (item : B2t2.item) -> List.map (row item) item.cases)
           (within part items))
  in
  introduction ^ summary items ^ String.concat "" (List.map part B2t2.parts) ^ attribution
;;

let () =
  match Sys.argv with
  | [| _; fixtures |] ->
    (match page (B2t2.suite (Case.all fixtures)) with
     | text ->
       set_binary_mode_out stdout true;
       print_string text
     | exception Failure problem ->
       prerr_endline ("datasheet: " ^ problem);
       exit 1)
  | _ ->
    prerr_endline "usage: datasheet FIXTURES";
    exit 2
;;
