open Common
(* Lazy Smooth Weighted Round Robin (single-step API) with credit carry-over. *)
module Swrr_cycle : CYCLIC = struct
  let name = "SWRR(lazy, cycle)"
  (* Per-delegate record within the current cycle. *)
  type recd = { stake:int; credit:int; last:int }

  (** Inter-cycle memory: delegate name → [recd]. *)
  type memory = recd StrMap.t

  type state = {
    now : int;           (* within-cycle step *)
    total : int;         (* sum of stakes in this cycle *)
    mem  : memory;       (* working map for this cycle *)
    produced : delegate list; (* winners produced so far, reverse-accumulator *)
  }

  (* Empty memory between cycles. *)
  let init_mem () = StrMap.empty

  (* Bring all delegates forward to time [now]:
      credit := credit + stake * (now - last), last := now. *)
  let materialize now (m:memory) : memory =
    StrMap.mapi (fun _ v ->
      let eff = v.credit + v.stake * (now - v.last) in
      { v with credit = eff; last = now }) m

  (* Total stake for this cycle from fresh input. *)
  let recompute_total (inp:input) = total_stake inp

  (** Prepare the cycle:
      - carry credits for delegates present in [input],
      - initialize new ones with [credit = 0],
      - reset [last = 0] (cycle time starts at 0),
      - drop delegates absent from [input]. *)
  let begin_cycle ~rng:_ ~input ~mem =
  (* normalize timestamps: carry credits, reset last = 0 *)
  let base =
    List.fold_left
      (fun acc (d,s) ->
         match StrMap.find_opt d mem with
         | Some v ->
             StrMap.add d { stake = s; credit = v.credit; last = 0 } acc
         | None ->
             StrMap.add d { stake = s; credit = 0; last = 0 } acc)
      StrMap.empty input
  in
  let total = recompute_total input in
  { now = 0; total; mem = base; produced = [] }

  (** Choose the max-scoring delegate at [now].
      Tie-break is deterministic via StrMap key order (lexicographic). *)
  let argmax m now =
    StrMap.fold (fun d v cur ->
      let sc = v.credit + v.stake * (now - v.last) in
      match cur with
      | None -> Some (d,v,sc)
      | Some (_,_,best) -> if sc > best then Some (d,v,sc) else cur
    ) m None

  (** One step (one slot). Returns:
      - [Some (winner, st')] on success
      - [None] if there is no candidate (empty map or all stakes are zero)
      This function performs no loops; call it repeatedly as needed. *)
  let step st =
    match argmax st.mem st.now with
    | None -> ("", st)
    | Some (w, v, score) ->
        let new_v = { stake = v.stake; credit = score - st.total; last = st.now } in
        let mem' = StrMap.add w new_v st.mem in
        (w, { st with mem = mem'; now = st.now + 1; produced = w :: st.produced })

  (** Finalize the cycle:
      materialize everyone to [now] and drop zero-stake delegates.
      Use the returned [memory] as the input memory for the next cycle. *)
  let finalize_cycle st =
    materialize st.now st.mem |> fun m -> StrMap.filter (fun _ v -> v.stake > 0) m

  let run_cycle rng input ~r ~mem =
    let st0 = begin_cycle ~rng ~input ~mem in
    let rec loop i st = if i = r then st else let (_w, st') = step st in loop (i+1) st' in
    let stf = loop 0 st0 in
    (Array.of_list (List.rev stf.produced), finalize_cycle stf)
end
