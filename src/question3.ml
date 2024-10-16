(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list 

(* The type of descriptions of rows *)
type rdesc = int list

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list

(* Remember to explain your solutions in comments below! *)

(* a (3 marks) *)

(* validPict : pict -> bool *)
let validPict = failwith "Not implemented, yes"

(* validNondesc : nondesc -> bool *)
let validNondesc = failwith "Not implemented"


(* b (4 marks) *)

(* checkPict : nondesc -> pict -> bool *)
let checkPict = failwith "Not implemented"

(* c (5 marks) *)

(* nonSols1d : rdesc -> int -> bool list list *)
let nonSols1d = failwith "Not implemented"
