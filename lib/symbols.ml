let all =
  [ "in", "∈"
  ; "notin", "∉"
  ; "le", "≤"
  ; "ge", "≥"
  ; "ne", "≠"
  ; "to", "→"
  ; "approx", "≈"
  ; "times", "×"
  ; "neg", "¬"
  ; "wedge", "∧"
  ; "vee", "∨"
  ; "alpha", "α"
  ; "beta", "β"
  ; "gamma", "γ"
  ; "delta", "δ"
  ; "epsilon", "ε"
  ; "zeta", "ζ"
  ; "eta", "η"
  ; "theta", "θ"
  ; "iota", "ι"
  ; "kappa", "κ"
  ; "lambda", "λ"
  ; "mu", "μ"
  ; "nu", "ν"
  ; "xi", "ξ"
  ; "pi", "π"
  ; "rho", "ρ"
  ; "sigma", "σ"
  ; "tau", "τ"
  ; "upsilon", "υ"
  ; "phi", "φ"
  ; "chi", "χ"
  ; "psi", "ψ"
  ; "omega", "ω"
  ; "Gamma", "Γ"
  ; "Delta", "Δ"
  ; "Theta", "Θ"
  ; "Lambda", "Λ"
  ; "Xi", "Ξ"
  ; "Pi", "Π"
  ; "Sigma", "Σ"
  ; "Phi", "Φ"
  ; "Psi", "Ψ"
  ; "Omega", "Ω"
  ; "_0", "₀"
  ; "_1", "₁"
  ; "_2", "₂"
  ; "_3", "₃"
  ; "_4", "₄"
  ; "_5", "₅"
  ; "_6", "₆"
  ; "_7", "₇"
  ; "_8", "₈"
  ; "_9", "₉"
  ]
;;

let typed line =
  match String.rindex_opt line '\\' with
  | None -> None
  | Some start ->
    let name = String.sub line (start + 1) (String.length line - start - 1) in
    let named = function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
      | _ -> false
    in
    if String.for_all named name then Some (start, name) else None
;;

let complete line =
  Option.map
    (fun (start, name) ->
       let found =
         match List.assoc_opt name all with
         | Some symbol -> [ name, symbol ]
         | None ->
           List.filter (fun (known, _) -> String.starts_with ~prefix:name known) all
       in
       start, List.map (fun (known, symbol) -> "\\" ^ known, symbol) found)
    (typed line)
;;
