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

val name : t -> string
