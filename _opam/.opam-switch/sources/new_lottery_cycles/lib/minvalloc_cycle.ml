open Common

module Minvalloc_cycle : CYCLIC = struct
  let name = "MinVAlloc(cycle)"
  type memory = float StrMap.t

  type state = {
    input : input;
    r : int;
    seq : delegate array;
  }

  let init_mem () = StrMap.empty

  let entitlements_with_carry ~(mem:memory) (inp:input) (r:int) =
    let s_tot = total_stake inp in
    if s_tot = 0 then List.map (fun (d,_) -> (d, 0.0)) inp
    else
      let sf = float_of_int s_tot in
      List.map (fun (d,w) ->
        let base = float_of_int w *. float_of_int r /. sf in
        let carry = Option.value (StrMap.find_opt d mem) ~default:0.0 in
        (d, max 0.0 (base -. carry))) inp

  let counts ~(mem:memory) inp r =
    let e = entitlements_with_carry ~mem inp r in
    let cE = 0.0 :: cumulative_sum (List.map snd e) in
    let u = Random.float 1.0 in
    let rec loop ce dels acc =
      match ce, dels with
      | c0::c1::tl, (d,_)::dtl ->
          let ri = floor (u +. c1) - floor (u +. c0) in
          loop (c1::tl) dtl ((d,ri)::acc)
      | _ -> List.rev acc
    in loop cE inp []

  let build_sequence cs =
    cs |> List.concat_map (fun (d,k) -> replicate d k) |> Array.of_list

  let begin_cycle ~rng:_ ~input ~mem = ignore mem; { input; r = 0; seq = [||] }

  let step st =
    match st.seq with
    | [||] -> (match st.input with (d,_)::_ -> (d, st) | [] -> ("", st))
    | _ -> (st.seq.(0), st)

  let finalize_cycle st =
    let r = st.r in
    let seq = st.seq in
    let hist = Hashtbl.create 17 in
    Array.iter (fun d -> Hashtbl.replace hist d (1 + Option.value (Hashtbl.find_opt hist d) ~default:0)) seq;
    let s_tot = total_stake st.input in
    List.fold_left
      (fun m (d,w) ->
         let real = Option.value (Hashtbl.find_opt hist d) ~default:0 |> float_of_int in
         let expected = if s_tot = 0 then 0.0 else (float_of_int w) *. float_of_int r /. float_of_int s_tot in
         StrMap.add d (real -. expected) m)
      StrMap.empty st.input

  let run_cycle _rng input ~r ~mem =
    let cs = counts ~mem input r in
    let seq = build_sequence cs in
    let st = { input; r; seq } in
    (seq, finalize_cycle st)
end
