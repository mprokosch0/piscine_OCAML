module Card =
  struct
    module Color =
      struct
        type t = Spade | Heart | Diamond | Club

        let all = [Spade; Heart; Diamond; Club]

        let toString : t -> string = function
          | Spade -> "S"
          | Heart -> "H"
          | Diamond -> "D"
          | Club -> "C"

        let toStringVerbose : t -> string = function
          | Spade -> "Spade"
          | Heart -> "Heart"
          | Diamond -> "Diamond"
          | Club -> "Club"
      end

    module Value =
      struct
        type t = T2 | T3 | T4 | T5 | T6 | T7 | T8 | T9 | T10 | Jack | Queen | King | As

        let all = [T2; T3; T4; T5; T6; T7; T8; T9; T10; Jack; Queen; King; As]

        let toInt : t -> int = function
          | T2 -> 1
          | T3 -> 2
          | T4 -> 3
          | T5 -> 4
          | T6 -> 5
          | T7 -> 6
          | T8 -> 7
          | T9 -> 8
          | T10 -> 9
          | Jack -> 10
          | Queen -> 11
          | King -> 12
          | As -> 13

        let toString : t -> string = function
          | T2 -> "2"
          | T3 -> "3"
          | T4 -> "4"
          | T5 -> "5"
          | T6 -> "6"
          | T7 -> "7"
          | T8 -> "8"
          | T9 -> "9"
          | T10 -> "10"
          | Jack -> "J"
          | Queen -> "Q"
          | King -> "K"
          | As -> "A"

        let toStringVerbose : t -> string = function
          | T2 -> "2"
          | T3 -> "3"
          | T4 -> "4"
          | T5 -> "5"
          | T6 -> "6"
          | T7 -> "7"
          | T8 -> "8"
          | T9 -> "9"
          | T10 -> "10"
          | Jack -> "Jack"
          | Queen -> "Queen"
          | King -> "King"
          | As -> "As"

        let fromInt (value : int) : t =
          let rec whichOne = function
            | [] -> invalid_arg "No type correspond to the int value"
            | elem :: left when toInt elem = value -> elem
            | _ :: left -> whichOne left in

          whichOne all

        let next (value : t) =
          let nxt = (toInt value) + 1 in
          if (nxt <= 13) then
            fromInt nxt
          else
            invalid_arg "There is no next value to As"
          
        let previous (value : t) =
          let prev = (toInt value) - 1 in
          if (prev >= 0) then
            fromInt prev
          else
            invalid_arg "There is no previous value to T2"
      end
      
    type t = (Value.t * Color.t)

    let newCard (v : Value.t) (c : Color.t) : t =
      (v, c)

    let allSpades = List.map (fun (x) -> (x, Color.Spade)) Value.all
    let allHearts = List.map (fun (x) -> (x, Color.Heart)) Value.all
    let allDiamonds = List.map (fun (x) -> (x, Color.Diamond)) Value.all
    let allClubs = List.map (fun (x) -> (x, Color.Club)) Value.all
    let all = List.concat [allSpades; allHearts; allDiamonds; allClubs]

    let getValue (elem : t) : Value.t =
      let (a, b) = elem in
      a

    let getColor (elem : t) : Color.t =
      let (a, b) = elem in
      b

    let toString (elem : t) : string =
      let (a, b) = elem in
      Printf.sprintf "%s%s" (Value.toString a) (Color.toString b)

    let toStringVerbose (elem : t) : string =
      let (a, b) = elem in
      Printf.sprintf "Card(%s, %s)" (Value.toStringVerbose a) (Color.toStringVerbose b)

    let compare (a : t) (b : t) : int =
      let (x, c) = a in
      let (y, c) = b in
      let diff = (Value.toInt x) - (Value.toInt y) in
      if diff < 0 then
        -1
      else if diff = 0 then
        0
      else
        1

    let max (a : t) (b : t) : t =
      let (x, c) = a in
      let (y, c) = b in
      if (Value.toInt x) >= (Value.toInt y) then
        a
      else
        b

    let min (a : t) (b : t) : t =
      let (x, c) = a in
      let (y, c) = b in
      if (Value.toInt x) <= (Value.toInt y) then
        a
      else
        b

    let best (lst : t list) : t =
      if List.is_empty lst then
        invalid_arg "Best: list cannot be empty"
      else
        List.fold_left max (newCard Value.T2 Color.Spade) lst

    let isOf (elem : t) (col : Color.t) : bool =
      let (v, c) = elem in
      c = col

    let isSpade (elem : t) : bool =
      let (v, c) = elem in
      c = Color.Spade

    let isHeart (elem : t) : bool =
      let (v, c) = elem in
      c = Color.Heart

    let isDiamond (elem : t) : bool =
      let (v, c) = elem in
      c = Color.Diamond

    let isClub (elem : t) : bool =
      let (v, c) = elem in
      c = Color.Club

  end

type t = Card.t list

let newDeck () : t =
  let rec fill_deck (init : t) (res : t) =
    if List.is_empty init then
      res
    else
      let len = List.length init in
      let idx = Random.int len in
      let elem = List.nth init idx in
      fill_deck (List.filteri (fun i _ -> i <> idx) init) (elem :: res)
  in
  fill_deck Card.all []
    
let toStringList (lst : t) : string list =
  let rec fill_list (res : string list) = function
    | [] -> List.rev res
    | elem :: left -> fill_list ((Card.toString elem) :: res) left
  in
  fill_list [] lst

let toStringListVerbose (lst : t) : string list =
  let rec fill_list (res : string list) = function
    | [] -> List.rev res
    | elem :: left -> fill_list ((Card.toStringVerbose elem) :: res) left
  in
  fill_list [] lst

let drawCard : t -> (Card.t * t) = function
  | [] -> raise (Failure "drawCard: deck is empty")
  |elem :: left -> (elem, left)