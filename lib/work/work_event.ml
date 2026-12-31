type t =
  | Items_elaborated
  | Ranges_derived
  | Inputs_scanned
  | Inputs_digested
  | Contracts_validated
  | Workers_started
  | Worker_requests
  | Results_materialized
  | Results_reused
  | Results_opened
  | Column_passes
  | Cells_fetched
  | Cells_formatted
[@@deriving enumerate]

let name = function
  | Items_elaborated -> "items elaborated"
  | Ranges_derived -> "ranges derived"
  | Inputs_scanned -> "inputs scanned"
  | Inputs_digested -> "inputs digested"
  | Contracts_validated -> "contracts validated"
  | Workers_started -> "workers started"
  | Worker_requests -> "worker requests"
  | Results_materialized -> "results materialized"
  | Results_reused -> "results reused"
  | Results_opened -> "results opened"
  | Column_passes -> "column passes"
  | Cells_fetched -> "cells fetched"
  | Cells_formatted -> "cells formatted"
;;
