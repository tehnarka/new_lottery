open Common

module Fenwick = struct
  type t = { n:int; bit:int array }
  let make n =
    let bit = Array.make (n+1) 0 in
    let rec add i =
      if i <= n then (bit.(i) <- bit.(i) + 1; add (i + (i land (-i)))) else ()
    in
    let rec loop i = if i<=n then (add i; loop (i+1)) in
    loop 1; { n; bit }
  let sum t i =
    let rec go idx acc =
      if idx > 0 then go (idx - (idx land (-idx))) (acc + t.bit.(idx))
      else acc
    in go i 0
  let total t = sum t t.n
  let add t i delta =
    let rec go idx =
      if idx <= t.n then (t.bit.(idx) <- t.bit.(idx) + delta; go (idx + (idx land (-idx)))) else ()
    in go i
  let remove t i = add t i (-1)
  let find_by_order t k =
    let base =
      let p = ref 1 in while (!p lsl 1) <= t.n do p := !p lsl 1 done; !p
    in
    let idx = ref 0 and acc = ref 0 and p = ref base in
    while !p > 0 do
      let nxt = !idx + !p in
      if nxt <= t.n && !acc + t.bit.(nxt) < k then (idx := nxt; acc := !acc + t.bit.(nxt));
      p := !p lsr 1
    done;
    !idx + 1
end

let sssa (rng:Random.State.t) (base:output) : output =
  let r = Array.length base in
  let counts =
    Array.fold_left
      (fun m d ->
         let c = Option.value (Common.StrMap.find_opt d m) ~default:0 in
         Common.StrMap.add d (c+1) m)
      Common.StrMap.empty base
    |> Common.StrMap.to_seq |> List.of_seq
    |> List.sort (fun (_,a) (_,b) -> compare b a)
  in
  let ft = Fenwick.make r in
  let rec assign bakers acc =
    match bakers with
    | [] -> acc
    | (_, q) :: tl when q <= 0 -> assign tl acc
    | (d, q) :: tl ->
        let rec pick j acc' =
          if j = q then acc'
          else
            let n = Fenwick.total ft in
            let stride = float_of_int n /. float_of_int q in
            let offset = Random.State.float rng (max 1.0 stride) in
            let p = Common.floor (offset +. float_of_int j *. stride) in
            let rank = (p mod (max 1 n)) + 1 in
            let idx = Fenwick.find_by_order ft rank in
            Fenwick.remove ft idx;
            pick (j+1) ((idx-1, d) :: acc')
        in
        assign tl (pick 0 acc)
  in
  let pairs = assign counts [] in
  Array.init r (fun i -> match List.assoc_opt i pairs with Some d -> d | None -> base.(i))
