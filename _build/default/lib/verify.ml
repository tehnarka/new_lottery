open Common

module Make (A:CYCLIC) = struct
  (** Build a histogram (delegate -> actual count) from an output array. *)
  let histogram (out:output) =
    let h = Hashtbl.create 17 in
    Array.iter (fun d ->
      Hashtbl.replace h d (1 + Option.value (Hashtbl.find_opt h d) ~default:0))
      out;
    h

  (** Compute L1 error: sum over delegates of |actual - expected|. *)
  let l1_error ~(input:input) ~(r:int) out =
    let s_tot = total_stake input in
    let expect (_d,s) =
      if s_tot = 0 then 0.0
      else float_of_int s *. float_of_int r /. float_of_int s_tot
    in
    let h = histogram out in
    input
    |> List.map (fun (d,s) ->
         abs_float ((float_of_int (Option.value (Hashtbl.find_opt h d) ~default:0)) -. expect (d,s)))
    |> List.fold_left ( +. ) 0.0

  (** Run algorithm once and return output, global L1 error, and updated memory. *)
  let run_and_report rng ~(input:input) ~(r:int) ~(mem:A.memory) =
    let (out, mem') = A.run_cycle rng input ~r ~mem in
    let err = l1_error ~input ~r out in
    (out, err, mem')

  (** Pretty-print per-delegate distribution:
      expected, actual, and error for each delegate. *)
  let print_distribution ~(input:input) ~(r:int) (out:output) =
    let s_tot = total_stake input in
    let h = histogram out in
    let sorted = List.sort (fun (a, _) (b, _) -> compare a b) input in
    Format.printf "@[<v 2>Distribution:@,%10s %10s %10s %10s@,"
      "Delegate" "Expected" "Actual" "Error";
    List.iter (fun (d, s) ->
      let expected =
        if s_tot = 0 then 0.0
        else float_of_int s *. float_of_int r /. float_of_int s_tot
      in
      let actual = Option.value (Hashtbl.find_opt h d) ~default:0 in
      let error  = float_of_int actual -. expected in
      Format.printf "%10s %10.2f %10d %+10.2f@,"
        d expected actual error
    ) sorted;
    Format.printf "@]@."
end
