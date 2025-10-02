open Common

module Lowvalloc_cycle : CYCLIC = struct
  let name = "LowVAlloc(cycle)"
  type memory = float StrMap.t
  type state = { input:input; r:int; seq:delegate array; }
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

  let counts ~(mem:memory) stks r =
    let e = entitlements_with_carry ~mem stks r in
    let gi = List.map (fun (d,ei) -> (d, floor ei)) e in
    let used = gi |> List.map snd |> sum_int in
    let residual = r - used in
    if residual <= 0 then gi
    else
      let frac = List.map (fun (d,ei) -> (d, ei -. Float.floor ei)) e in
      let top =
        frac |> List.sort (fun (_,a) (_,b) -> Float.compare b a)
             |> (fun xs ->
                  let rec take k ys acc =
                    match k, ys with
                    | 0, _ | _, [] -> List.rev acc
                    | k, (d,_)::tl -> take (k-1) tl ((d,1)::acc)
                  in take residual xs [])
      in
      let add_map = List.to_seq top |> Hashtbl.of_seq in
      List.map (fun (d,k) -> let extra = Option.value (Hashtbl.find_opt add_map d) ~default:0 in (d, k + extra)) gi

  let build_sequence cs = cs |> List.concat_map (fun (d,k) -> replicate d k) |> Array.of_list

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
