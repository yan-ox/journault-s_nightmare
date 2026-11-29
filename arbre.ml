type 'a btree =
    |E                              (*arbre vide*)
    |N of 'a * 'a btree * 'a btree  (*noeud*)

type 'a gtree =
    |GN of 'a * 'a gtree list

(*R.3-1*)
let est_videb (ab : 'a btree): bool =
    match ab with
        |E -> true
        |_ -> false
(*R.3-2*)
let hautb (ab : 'a btree): int =
    let rec haux (ab : 'a btree) (acc : int): int =
        match ab with
            |E -> acc
            |N(_, g, d) -> max (haux g (acc + 1)) (haux d (acc + 1))
    in haux ab (-1)
(*R.3-3*)
let tailleg (ag : 'a gtree): int =
    let rec taux (ag : 'a gtree) (acc : int) : int =
        match ag with
            |GN(_, lag) -> listaux lag (acc + 1)
    and listaux (lag : 'a gtree list) (acc : int): int =
        match lag with
            |ag :: tlag -> listaux tlag (taux ag (acc))
            |_  -> acc
    in taux ag 0
(*R.3-6*)
let rec est_present (ab : 'a btree) (x : 'a): bool =
    match ab with
        |E -> false
        |N(a, g, d) -> if a = x then true else est_present g x || est_present d x
(*R.3-7*)
let rec minmax (ab : 'a btree): (int*int) option =
    match ab with
        |N(x, g, d) -> begin
            let g2, d2 = minmax g, minmax d in 
            match g2, d2 with
            |Some (mi, ma), Some (mi1, ma1) -> let mi2, ma2 = min mi mi1, max ma ma1 in Some (min mi2 x, max ma2 x)
            |Some (mi, ma), None -> Some (min mi x, max ma x)
            |None, Some (mi, ma) -> Some (min mi x, max ma x)
            |None, None -> Some(x, x)
        end
        |E -> None
(*R.3-8*)
let minmax2 (ab : 'a btree): (int*int) option =
    let rec minmaux (ab : 'a btree) (mini : int) (maxi : int) : int*int =
        match ab with
            |N(x, g, d) -> let (mi1, ma1), (mi2, ma2) = minmaux g (min mini x) (max x maxi), minmaux d (min mini x) (max x maxi) in (min mi2 mi1, max ma2 ma1 )
            |_ -> mini, maxi
    in 
    match ab with
        |N(x, g, d) ->let (mi1, ma1), (mi2, ma2) = minmaux g x x, minmaux d x x in Some(min mi2 mi1, max ma2 ma1 )
        |E -> None
(*R.3-15*)
let rec profondb (ab : 'a btree): 'a list =
    match ab with
    |N(x, g, d) -> x :: profondb g @ profondb d
    |E -> [] 
(*R.3-18*)
let largeurb (ab : 'a btree): 'a list =
    let q = Queue.create () in
    let rec largaux (ab : 'a btree) (l : 'a list) (q : 'a btree Queue.t): 'a list =
        match ab with
            |N(x, g, d) -> Queue.push g q; Queue.push d q; largaux (Queue.pop q) (x :: l) q
            |E -> l
    in List.rev (largaux ab [] q)

(*R. 3-20*)
let rec appart_bin (ab : 'a btree)(x: 'a): bool =
    match ab with
    |E -> false
    |N(y, g, d) -> (x = y) || (x < y && appart_bin g x) || (x > y && appart_bin d x)

(*R. 3-21*)
let rec est_rech (ab : 'a btree): bool =
    let rec forall(f: 'a -> bool)(ab : 'a btree): bool =
        match ab with
        |E -> true
        |N(x, g, d) -> f x && (forall f g) && (forall f d) in
    match ab with
    |E -> true
    |N(x, g, d) ->
        forall (fun y -> y < x) g
        && forall (fun y -> y >= x) d
        && est_rech g && est_rech d

(*R. 3-22*)
let est_abr2 (ab : int btree): bool =
    let rec parcours (b: int btree) (inf: int) (sup: int): bool =
        match b with
        |N(x, g, d) -> (x <= inf) && (x >= sup) && (parcours g inf x) && (parcours d x sup)
        |E -> true in
    parcours ab min_int max_int

(*R. 3-23*)
exception Imparfait
let est_parfait (ab : 'a btree): bool =
    let rec aux (ab : 'a btree): int =
        match ab with
        |E -> 0
        |N(_, g, d) -> begin let hg = aux g in if hg <> aux d then raise Imparfait else hg + 1 end in
    try
        ignore(aux ab);
        true
    with
    |Imparfait -> false

(*R.3-24*)
let est_parfait (ab : 'a btree): bool =
    let rec parfaux (ab : 'a btree) (prof : int): int =
        match ab with
            |N(_, g, d) -> let pg, pd = parfaux g (prof + 1), parfaux d (prof + 1) in
                if pg = pd then pg else -2
            |E -> prof
    in not (parfaux ab (-1) = -2)

let ag = GN(1, [GN(2, [GN(4, [])]); GN(3, [])])
let ab = N(1, N(2, N(4, E, E), E), N(3, E, E))
let abp = N(1, N(2, E, E), N(3, E, E))
let () = assert(tailleg ag = 4)
let () = assert(est_present ab 3)
let () = assert(minmax ab = Some(1, 4))
let () = assert(minmax2 ab = Some(1, 4))
let () = assert(largeurb ab = [1; 2; 3; 4])
let () = assert((est_parfait abp))