(* Common definitions shared across allocation algorithms. *)

(* A delegate is identified by a string. *)
type delegate = string

(* A pair of delegate and its stake. *)
type delegate_stake = delegate * int

(* Input to a cycle: list of delegates with their stakes. *)
type input = delegate_stake list

(* Output of a cycle: array of delegates chosen for each slot. *)
type output = delegate array

(* String-keyed map (for delegate → value). *)
module StrMap = Map.Make(String)

let sum_int xs = List.fold_left ( + ) 0 xs
let sum_float xs = List.fold_left ( +. ) 0.0 xs

(* Floor to int (safe wrapper). *)
let floor (x:float) = int_of_float (Float.floor x)
let clamp_nonneg x = if x < 0 then 0 else x
let total_stake inp = List.map snd inp |> sum_int

(** [replicate x k] produces a list with [x] repeated [k] times. *)
let replicate x k = 
  let rec go acc i = 
    if i<=0 then acc 
    else go (x::acc) (i-1) 
  in 
  List.rev (go [] k)

(* Cumulative sum over a list of floats.
    Returns the prefix sums, same length as input. *)
let cumulative_sum xs =
  let _, acc = List.fold_left (fun (r,out) v -> let r'=r+.v in (r', out @ [r'])) (0.0,[]) xs in acc


(* Signature of a cycle-based allocation algorithm. *)
module type CYCLIC = sig
  val name : string
  type memory (* cross-cycle memory: state carried from one cycle to the next *)  
  type state (* intra-cycle state: local state for step-by-step iteration *)

  (* Initialize empty cross-cycle memory. *)
  val init_mem : unit -> memory

  (* Prepare the algorithm for a new cycle, given RNG, input, and previous memory. *)
  val begin_cycle : rng:Random.State.t -> input:input -> mem:memory -> state

  (* Perform one step (slot assignment) inside the cycle. *)
  val step : state -> delegate * state

  (* Finalize the cycle, returning new cross-cycle memory. *)
  val finalize_cycle : state -> memory

  (* Run the entire cycle at once, producing the full output sequence
      and the updated memory. *)
  val run_cycle : Random.State.t -> input -> r:int -> mem:memory -> output * memory
end

(* Functor to run multiple cycles in sequence with a given algorithm. *)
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
