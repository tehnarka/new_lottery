type delegate = string
type delegate_stake = delegate * int
type input = delegate_stake list
type output = delegate array

module StrMap = Map.Make(String)

let sum_int xs = List.fold_left ( + ) 0 xs
let sum_float xs = List.fold_left ( +. ) 0.0 xs
let floor (x:float) = int_of_float (Float.floor x)
let clamp_nonneg x = if x < 0 then 0 else x
let total_stake inp = List.map snd inp |> sum_int
let replicate x k = let rec go acc i = if i<=0 then acc else go (x::acc) (i-1) in List.rev (go [] k)
let cumulative_sum xs =
  let _, acc = List.fold_left (fun (r,out) v -> let r'=r+.v in (r', out @ [r'])) (0.0,[]) xs in acc

module type CYCLIC = sig
  val name : string
  type memory
  type state
  val init_mem : unit -> memory
  val begin_cycle : rng:Random.State.t -> input:input -> mem:memory -> state
  val step : state -> delegate * state
  val finalize_cycle : state -> memory
  val run_cycle : Random.State.t -> input -> r:int -> mem:memory -> output * memory
end

module Runner (A:CYCLIC) = struct
  let run_many rng ~(cycles:(input * int) list) =
    let rec loop mem cs acc =
      match cs with
      | [] -> List.rev acc
      | (inp, r) :: tl ->
        let (out, mem') = A.run_cycle rng inp ~r ~mem in
        loop mem' tl (out :: acc)
    in loop (A.init_mem ()) cycles []
end
