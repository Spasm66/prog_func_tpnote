(*ex 1*)
let  make_list n e =
    let rec aux c n e l =
        if c = n then l
        else aux (c+1) n e (e::l)
    in aux 0 n e []
let _ = make_list 5 3

(*ex 2*)
let make_zeros n =
    make_list n 0
let _ = make_zeros 7

(*ex 3*)
let get_nth l i =
    let rec aux l i c =
        match l with
        | h::q -> if c = i then h else aux q i (c+1)
    in aux l i 0
let _ = get_nth [1;2;3;4;5] 2

(*ex 4*)
let set_nth l i e =
    let rec aux l acc i c e=
        match l with
        | h::q -> if c != i then aux q (h::acc) i (c+1) e
                                else (List.rev (e::acc))@q
    in aux l [] i 0 e
let _ = set_nth [1;2;3;4;5] 2 8

(*ex 5*)
let get_nth_opt l i =
    let rec aux l i c =
        match l with
        | [] -> None
        | h::q -> if c = i then Some h else aux q i (c+1)
    in aux l i 0
let _ = get_nth_opt [1;2;3;4;5] 3

(*ex 6*)
type grid = int list list
let make_empty_grid size =
    let rec aux size c grid =
        if c < size then aux size (c+1) ((make_zeros size)::grid)
        else grid
    in aux size 0 []
let g10 = make_empty_grid 10

(*ex 7*)
let rec grid_size grid =
    match grid with
    | [] -> 0
    | _::q -> 1 + grid_size q
let _ = grid_size g10

(*ex 8*)
let correct_z_p grid z = grid_size grid > z && z >= 0
let _ = correct_z_p g10 0

(*ex 9*)
let correct_coor_p grid li co = grid_size grid > li && li >= 0 && grid_size grid > co && co >= 0
let _ = correct_coor_p g10 8 9

(*ex 10*)
let get_square grid line column = get_nth (get_nth grid line) column
let _ = get_square g1 2 4

(*ex 11*)
let set_square grid line column n = set_nth grid line (set_nth (get_nth grid line) column n)
let g1 = set_square g10 2 4 13