open Common
(* Minimal-Variance Allocation (cycle-based) with carry-over memory. *)
module Minvalloc_cycle : CYCLIC = struct
  let name = "MinVAlloc(cycle)"

  (* Inter-cycle memory: delegate -> carry (real - expected) from the previous cycle. *)
  type memory = float StrMap.t

  (* Cycle-local state (used only to finalize statistics). *)
  type state = {
    input : input;   (* delegates and their stakes for this cycle *)
    r : int;         (* number of slots to allocate in this cycle *)
    seq : delegate array;    (* realized sequence of winners (length = sum of counts) *)
  }

   (* Empty carry at bootstrap. *)
  let init_mem () = StrMap.empty

  (* Compute per-delegate *effective* entitlements for this cycle:
      base := w * r / sum_w; then apply carry: entitlement := max(0, base - carry_d).
      Positive carry means the delegate received *more* than expected previously, so we reduce current base; 
      negative carry increases it to compensate under-allocation. *)
  let entitlements_with_carry ~(mem:memory) (inp:input) (r:int) =
    let s_tot = total_stake inp in
    if s_tot = 0 then List.map (fun (d,_) -> (d, 0.0)) inp
    else
      let sf = float_of_int s_tot in
      List.map (fun (d,w) ->
        let base = float_of_int w *. float_of_int r /. sf in
        let carry = Option.value (StrMap.find_opt d mem) ~default:0.0 in
        (d, max 0.0 (base -. carry))) inp

  (** Deterministic low-variance rounding with a single uniform shift u in [0,1):
      Given cumulative entitlements C, per-delegate count is:
        ri = floor(u + C_{i}) - floor(u + C_{i-1}).
      Returns (delegate, count_i) list. *)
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

  (* Expand (delegate, count) into a flat sequence of winners. *)
  let build_sequence cs =
    cs 
    |> List.concat_map (fun (d,k) -> replicate d k) 
    |> Array.of_list

  (* Begin-cycle state stub (no precomputation here; [run_cycle] builds the sequence). *)
  let begin_cycle ~rng:_ ~input ~mem = ignore mem; { input; r = 0; seq = [||] }

  (** Single step placeholder (not used by [run_cycle]):
      - If sequence is empty, fallback to the first delegate of [input] (if any).
      - Otherwise, return the first element of [seq] *without consuming it*.
      NOTE: This is intentionally a no-op step for MinVAlloc; full allocation is done in [run_cycle]. *)
  let step st =
    match st.seq with
    | [||] -> (match st.input with (d,_)::_ -> (d, st) | [] -> ("", st))
    | _ -> (st.seq.(0), st)

  (* Finalize cycle: compute new carry = (real - expected) for each delegate,
      where:
        real     := actual count in the realized sequence,
        expected := w * r / sum_w (no carry here; carry is reflected in counts already).
      The returned map is the memory to use in the next cycle. *)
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

  (** End-to-end cycle:
      1) compute counts with carry,
      2) build the realized sequence,
      3) compute carry (real - expected) for the next cycle. *)
  let run_cycle _rng input ~r ~mem =
    let cs = counts ~mem input r in
    let seq = build_sequence cs in
    let st = { input; r; seq } in
    (seq, finalize_cycle st)
end
