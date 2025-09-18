
open Funs 


let mem_by_fold (x : 'a) (lst : 'a list) : bool =
  fold (fun acc e -> acc || e = x) false lst


let is_there (lst : 'a list) (x : 'a) : bool =
  fold (fun acc e -> acc || e = x) false lst


let count_occ (lst : 'a list) (target : 'a) : int =
  fold (fun acc e -> if e = target then acc + 1 else acc) 0 lst


let uniq (lst : 'a list) : 'a list =
  fold
    (fun acc e -> if mem_by_fold e acc then acc else e :: acc)
    [] lst


let every_xth (x : int) (lst : 'a list) : 'a list =
  let (_, rev_out) =
    fold
      (fun (i, acc) e ->
         let i' = i + 1 in
         if i' mod x = 0 then (i', e :: acc) else (i', acc))
      (0, []) lst
  in
  fold (fun acc e -> e :: acc) [] rev_out
