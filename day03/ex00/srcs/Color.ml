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