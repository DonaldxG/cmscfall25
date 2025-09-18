let abs (x : int) : int = 
    if x < 0 then -x else x

let rev_tup(tup : 'a * 'b * 'c) : ('c * 'b * 'a) = 
    let(a, b, c) = tup in
    (c, b, a)

let is_even(x : int) : bool =
    x mod 2 = 0

let area (p: int * int) (q : int * int) : int =
    let (x1, y1) = p in 
    let (x2, y2) = q in
    let dx = abs(x1 - x2) in
    let dy = abs (y1 - y2) in
    dx * dy


    (* part2*)

    let rec fibonacci (n: int) : int = 
        if n = 0 then 0
        else if n = 1 then 1
        else fibonacci (n - 1) + fibonacci (n-2)

    let rec pow (x: int) (p : int) : int = 
        if p = 0 then 1
        else x * pow x (p-1)

    let rec log (x: int)(y : int) : int = 
        if y < x then 0
        else 1 + log x (y/x)

    let rec gcf (x : int) (y: int) : int = 
        if y = 0 then x
        else gcf y (x mod y)

    
    (* part 3*)

    let reverse (lst : 'a list) : 'a list =
    let rec rev_acc acc = function
        | [] -> acc
        | x :: xs -> rev_acc (x :: acc) xs
    in
    rev_acc [] lst


    let rec zip (lst1 : ('a * 'b) list) (lst2 : ('c * 'd) list)
    : ('a * 'b * 'c * 'd) list =
    match lst1, lst2 with
    | (a, b) :: t1, (c, d) :: t2 -> (a, b, c, d) :: zip t1 t2
    | _, _ -> []


    let rec merge (lst1 : 'a list) (lst2 : 'a list) : 'a list =
    match lst1, lst2 with
    | [], ys -> ys
    | xs, [] -> xs
    | x :: xs, y :: ys ->
        if x <= y then x :: merge xs (y :: ys)
        else y :: merge (x :: xs) ys


    let rec is_present (lst : 'a list) (x : 'a) : bool =
        match lst with
        | [] -> false
        | y :: ys -> (y = x) || is_present ys x


    let every_nth (n : int) (lst : 'a list) : 'a list =
    let rec loop i acc = function
        | [] -> reverse acc
        | x :: xs ->
            let i' = i + 1 in
            if i' mod n = 0 then loop i' (x :: acc) xs
            else loop i' acc xs
    in
    loop 0 [] lst


    let jumping_tuples
        (lst1 : ('a * 'b) list)
        (lst2 : ('c * 'a) list) : 'a list =
  
    let rec seconds_even i acc = function
        | [] -> reverse acc
        | (_, a) :: tl ->
            if i mod 2 = 0 then seconds_even (i + 1) (a :: acc) tl
            else seconds_even (i + 1) acc tl
    in
    let rec seconds_odd i acc = function
        | [] -> reverse acc
        | (_, a) :: tl ->
            if i mod 2 = 1 then seconds_odd (i + 1) (a :: acc) tl
            else seconds_odd (i + 1) acc tl
    in
    let rec firsts_even i acc = function
        | [] -> reverse acc
        | (a, _) :: tl ->
            if i mod 2 = 0 then firsts_even (i + 1) (a :: acc) tl
            else firsts_even (i + 1) acc tl
    in
    let rec firsts_odd i acc = function
        | [] -> reverse acc
        | (a, _) :: tl ->
            if i mod 2 = 1 then firsts_odd (i + 1) (a :: acc) tl
            else firsts_odd (i + 1) acc tl
    in
    let rec interleave l1 l2 =
        match l1, l2 with
        | x :: xs, y :: ys -> x :: y :: interleave xs ys
        | xs, [] -> xs
        | [], ys -> ys
    in
    let a = seconds_even 0 [] lst2 in
    let b = firsts_odd 0 [] lst1 in
    let c = firsts_even 0 [] lst1 in
    let d = seconds_odd 0 [] lst2 in
    let first_half = interleave a b in
    let second_half = interleave c d in
    first_half @ second_half

