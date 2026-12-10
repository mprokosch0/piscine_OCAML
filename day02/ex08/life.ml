type phosphate = string
type deoxyribose = string
type nucleobase = A | T | C | G | U | None
type nucleotide = phosphate * deoxyribose * nucleobase
type helix = nucleotide list
type rna = nucleobase list
type aminoacid =
  Stop | Ala | Arg | Asn | Asp | Cys | Gln | Glu | Gly | His | Ile
  | Leu | Lys | Met | Phe | Pro | Ser | Thr | Trp | Tyr | Val | None
type protein = aminoacid list

let rev_list (lst : 'a list) =
  let rec reverse (res : 'a list) = function
    | [] -> res
    | elem :: left -> reverse (elem :: res) left in
  reverse [] lst

let generate_nucleotide : char -> nucleotide = function
  | 'A' -> ("phosphate", "deoxyribose", A)
  | 'T' -> ("phosphate", "deoxyribose", T)
  | 'C' -> ("phosphate", "deoxyribose", C)
  | 'G' -> ("phosphate", "deoxyribose", G)
  | 'U' -> ("phosphate", "deoxyribose", U)
  | _ -> ("phosphate", "deoxyribose", None)

let print_nucleotide (nucl : nucleotide) =
  let (a, b, c) = nucl in
  print_string ("(" ^ a ^ ", " ^ b ^ ", ");
  match c with
  | A -> print_endline "A)"
  | T -> print_endline "T)"
  | C -> print_endline "C)"
  | G -> print_endline "G)"
  | U -> print_endline "U)"
  | None -> print_endline "None)"

let generate_helix (n : int) : helix =
  let rec create_helix_loop (count : int) (res : helix) =
    if (count <= 0) then
      res
    else
      let r = Random.int 4 in
      match r with
      | 0 -> create_helix_loop (count - 1) (generate_nucleotide 'A' :: res)
      | 1 -> create_helix_loop (count - 1) (generate_nucleotide 'T' :: res)
      | 2 -> create_helix_loop (count - 1) (generate_nucleotide 'C' :: res)
      | 3 -> create_helix_loop (count - 1) (generate_nucleotide 'G' :: res)
      | _ -> create_helix_loop (count - 1) (generate_nucleotide ' ' :: res) in
  create_helix_loop n []

let resolve_nucleobase = function
    | A -> "A"
    | T -> "T"
    | C -> "C"
    | G -> "G"
    | U -> "U"
    | None -> " "

let helix_to_string (h : helix) =
  let rec create_string (res : string) = function
    | [] -> res
    | (_, _, n) :: left -> create_string (res ^ (resolve_nucleobase n)) left in
  
  create_string "" h

let complementary_helix (h : helix) : helix =
  let compl_base = function
    | A -> 'T'
    | T -> 'A'
    | C -> 'G'
    | G -> 'C'
    | U -> 'U'
    | None -> ' ' in

  let rec gen_complementary (res : helix) = function
    | [] -> rev_list res
    | (_, _, n) :: left -> gen_complementary (generate_nucleotide (compl_base n) :: res) left in
  
  gen_complementary [] h

let generate_rna (h : helix) : rna =
  let rec loop_modify_T (res : rna) = function
    | [] -> rev_list res
    | (_, _, elem) :: left when elem = T -> loop_modify_T (U :: res) left
    | (_, _, elem) :: left -> loop_modify_T (elem :: res) left in
  
  loop_modify_T [] (complementary_helix h)

let rec print_rna = function
  | [] -> print_newline ()
  | elem :: left -> print_string (resolve_nucleobase elem); print_rna left

let rec print_triplets = function
  | (a, b, c) :: left -> (print_string ("(" ^ (resolve_nucleobase a) ^ ", " ^ (resolve_nucleobase b) ^ ", " ^ (resolve_nucleobase c) ^ ") "); print_triplets left)
  | _ -> print_newline ()

let generate_bases_triplets (r : rna) : (nucleobase * nucleobase * nucleobase) list =
  let rec gen_loop (res : (nucleobase * nucleobase * nucleobase) list) (r : rna) =
    match r with
    | elem1 :: elem2 :: elem3 :: left -> gen_loop ((elem1, elem2, elem3) :: res) left
    | _ -> rev_list res; in
  gen_loop [] r

let decode_arn (r : rna) : protein =
  let which_acid : (nucleobase * nucleobase * nucleobase) -> aminoacid = function
    | (U, A, (A | G)) | (U, G, A)          -> Stop
    | (G, C, _)                            -> Ala
    | (A, G, (A | G)) | (C, G, _)          -> Arg
    | (A, A, (C | U))                      -> Asn
    | (G, A, (C | U))                      -> Asp
    | (U, G, (C | U))                      -> Cys
    | (C, A, (A | G))                      -> Gln
    | (G, A, (A | G))                      -> Glu
    | (G, G, _)                            -> Gly
    | (C, A, (C | U))                      -> His
    | (A, U, (A | C | U))                  -> Ile
    | (C, U, _) | (U, U, (A | G))          -> Leu
    | (A, A, (A | G))                      -> Lys
    | (A, U, G)                            -> Met
    | (U, U, (C | U))                      -> Phe
    | (C, C, _)                            -> Pro
    | (U, C, _) | (A, G, (C | U))          -> Ser
    | (A, C, _)                            -> Thr
    | (U, G, G)                            -> Trp
    | (U, A, (C | U))                      -> Tyr
    | (G, U, _)                            -> Val
    | _                                    -> None
    in
  
  let rec decode_loop (res : protein) = function
    | [] -> rev_list res
    | elem :: left ->
      let acid = which_acid elem in
      match acid with
      | None -> rev_list res
      | Stop -> rev_list (acid :: res)
      | _ -> decode_loop (acid :: res) left in
  
  decode_loop [] (generate_bases_triplets r)

let string_of_protein (p : protein) : string =
  let rec build_str (res : string) = function
    | [] -> res
    | elem :: left when elem = Stop -> build_str (res ^ "Stop") left
    | elem :: left when elem = Ala -> build_str (res ^ "Alanine ") left
    | elem :: left when elem = Arg -> build_str (res ^ "Arginine ") left
    | elem :: left when elem = Asn -> build_str (res ^ "Asparagine ") left
    | elem :: left when elem = Asp -> build_str (res ^ "Aspartique ") left
    | elem :: left when elem = Cys -> build_str (res ^ "Cysteine ") left
    | elem :: left when elem = Gln -> build_str (res ^ "Glutamine ") left
    | elem :: left when elem = Glu -> build_str (res ^ "Glutamique ") left
    | elem :: left when elem = Gly -> build_str (res ^ "Glycine ") left
    | elem :: left when elem = His -> build_str (res ^ "Histidine ") left
    | elem :: left when elem = Ile -> build_str (res ^ "Isoleucine ") left
    | elem :: left when elem = Leu -> build_str (res ^ "Leucine ") left
    | elem :: left when elem = Lys -> build_str (res ^ "Lysine ") left
    | elem :: left when elem = Met -> build_str (res ^ "Methionine ") left
    | elem :: left when elem = Phe -> build_str (res ^ "Phenylalanine ") left
    | elem :: left when elem = Pro -> build_str (res ^ "Proline ") left
    | elem :: left when elem = Ser -> build_str (res ^ "Serine ") left
    | elem :: left when elem = Thr -> build_str (res ^ "Threonine ") left
    | elem :: left when elem = Trp -> build_str (res ^ "Tryptophane ") left
    | elem :: left when elem = Tyr -> build_str (res ^ "Tyrosine ") left
    | elem :: left when elem = Val -> build_str (res ^ "Valine ") left
    | _ :: left -> build_str (res ^ "") left in
  
    build_str "" p

let create_life () =
  Random.self_init ();
  let helix = generate_helix 30 in
  print_endline ("Generated helix:  " ^ helix_to_string helix);
  print_endline ("Complement helix: " ^ helix_to_string (complementary_helix helix));
  let arn = generate_rna helix in
  print_string "rna delivered:    ";
  print_rna arn;
  print_string "triplets generated: ";
  print_triplets (generate_bases_triplets arn);
  let protein = decode_arn arn in
  print_endline ("Protein generated: " ^ (string_of_protein protein))

let () =
  create_life ()