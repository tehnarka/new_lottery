open Common
module VMin = Verify.Make(Minvalloc_cycle.Minvalloc_cycle)
module VLow = Verify.Make(Lowvalloc_cycle.Lowvalloc_cycle)
module VSwr = Verify.Make(Swrr_cycle.Swrr_cycle)
module RunSwr = Runner(Swrr_cycle.Swrr_cycle)

let () =
  let rng = Random.State.make [| 0xC0FFEE |] in
  let cycles : (input * int) list =
    [ ([("A",60); ("B",40)], 50);
      ([("A",40); ("B",40); ("C",20)], 50);
      ([("B",70); ("C",30)], 50);
      ([("A",30); ("B",50); ("C",20); ("D",10)], 50);
      ([("B",55); ("C",25); ("D",20)], 50) ]
  in
  let rec loop_min mem = function
    | [] -> ()
    | (inp,r)::tl ->
        let (_out,e,mem') = VMin.run_and_report rng ~input:inp ~r ~mem in
        Printf.printf "[MinVAlloc] L1 error=%.4f\n%!" e;
        loop_min mem' tl
  in
  let rec loop_low mem = function
    | [] -> ()
    | (inp,r)::tl ->
        let (_out,e,mem') = VLow.run_and_report rng ~input:inp ~r ~mem in
        Printf.printf "[LowVAlloc] L1 error=%.4f\n%!" e;
        loop_low mem' tl
  in
  let rec loop_swr mem = function
    | [] -> ()
    | (inp,r)::tl ->
        let (_out,e,mem') = VSwr.run_and_report rng ~input:inp ~r ~mem in
        Printf.printf "[SWRR] pseudo-error=%.4f\n%!" e;
        loop_swr mem' tl
  in
  loop_min (Minvalloc_cycle.Minvalloc_cycle.init_mem ()) cycles;
  loop_low (Lowvalloc_cycle.Lowvalloc_cycle.init_mem ()) cycles;
  loop_swr (Swrr_cycle.Swrr_cycle.init_mem ()) cycles;
  ()
