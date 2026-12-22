(* The build knows only the two dimensions, K and the symbol implementation.
   Emit immutable OCaml constants with the same split and resolved names. *)
open Adapton
open Printf

let rec literal (s:Symbol.t) =
  let kind = match s.kind with
    | Symbol.Nat n -> sprintf "Symbol.Nat %d" n
    | Symbol.Text t -> sprintf "Symbol.Text %S" t
    | Symbol.Tag (x,t) -> sprintf "Symbol.Tag (%s,%s)" (literal x) (literal t)
    | Symbol.Call _ -> assert false in
  sprintf "{Symbol.h = %d; level = %d; kind = %s}" s.h s.level kind

let emit n =
  let cuts=Array.init n (fun i -> Symbol.whole_level (Symbol.nat i)) in
  let starts=Array.init n Fun.id |> Array.to_list
    |> Stdlib.List.filter (fun i -> i=0 || cuts.(i)>=3) |> Array.of_list in
  let m=Array.length starts in
  let split l h =
    let best=ref (l+1) in
    for u=l+2 to h-1 do
      if cuts.(starts.(u))>cuts.(starts.(!best)) then best:=u
    done; !best in
  let rec tree i p j q =
    let name=if i=0 && j=0 && p=m && q=m then "product"
      else sprintf "tile-%d-%d-%d-%d" i p j q in
    printf "(%s,(%d,%d,%d,%d)," (literal (Symbol.text name)) i p j q;
    let pair l r=printf "Pair(";l();printf ",\n";r();printf ")" in
    (if p-i>1 && p-i>=q-j then
       let u=split i p in pair (fun()->tree i u j q) (fun()->tree u p j q)
     else if q-j>1 then
       let v=split j q in pair (fun()->tree i p j v) (fun()->tree i p v q)
     else printf "Tile");
    printf ")" in
  printf "let plan%d = ([" n;
  Array.iter (fun x ->
    let tag t=literal(Symbol.tag (Symbol.nat x) t) in
    printf "(%d,%s,%s);\n" x (tag "left") (tag "right")) starts;
  printf "],\n";
  tree 0 m 0 m;
  printf ")\n";
  eprintf "PLAN %d %d %d\n" n m (2*m*m-1)

let () =
  printf "open Adapton\ntype branch=Tile | Pair of entry * entry\nand entry=Symbol.t * (int*int*int*int) * branch\n";
  emit 128; emit 512;
  printf "let select = function 128->plan128 | 512->plan512 | _ -> invalid_arg \"dimension\"\n"
