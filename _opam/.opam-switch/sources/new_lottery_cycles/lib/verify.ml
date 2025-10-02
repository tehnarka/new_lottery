open Common

module Make (A:CYCLIC) = struct
  let histogram (out:output) =
    let h = Hashtbl.create 17 in
    Array.iter (fun d -> Hashtbl.replace h d (1 + Option.value (Hashtbl.find_opt h d) ~default:0)) out; h

  let l1_error ~(input:input) ~(r:int) out =
    let s_tot = total_stake input in
    let expect (_d,s) = if s_tot=0 then 0.0 else (float_of_int s) *. float_of_int r /. float_of_int s_tot in
    let h = histogram out in
    input
    |> List.map (fun (d,s) ->
         abs_float ((float_of_int (Option.value (Hashtbl.find_opt h d) ~default:0)) -. expect (d,s)))
    |> List.fold_left ( +. ) 0.0

  let run_and_report rng ~(input:input) ~(r:int) ~(mem:A.memory) =
    let (out, mem') = A.run_cycle rng input ~r ~mem in
    let err = l1_error ~input ~r out in
    (out, err, mem')
end
