(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list;; 

(* The type of descriptions of rows *)
type rdesc = int list;;

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list;;

(* Remember to explain your solutions in comments below! *)

(* a (3 marks) *)

(* Helper function that takes in a list and returns the number of elements / length of the list *)
let rec len xs = 
     match xs with
       | [] -> 0
       | y :: ys -> 1 + len ys
;;

(* Helper function that takes in an integer list (type rDesc value) and checks if it is a valid rDesc value or not, returns true if 
   the value is a valid rDesc type value; returns false if otherwise *) 
let rec validRDesc desc = 
       (* If the rDesc type value has an integer element less than or equal to 0, then returns a false (invalid);
          if all the integer elements of rDesc type value are more than 0 or if rDesc type value is empty, then returns a true (valid) *)
       match desc with
         | [] -> true
         | x :: xs -> if x > 0 then
                                 validRDesc xs
                               else
                                 false
;;

(* Helper function that takes in rDesc list type values (int list list values) checks if all the rdesc type elements (int list elements) inside
   the rDesc list value are valid, returns true if yes; returns false if otherwise *)
let rec validElements xs = 
       (* If all int list elements (rDesc type elements) of the int list list (rDesc list) value are valid (checked by using validRDesc function), 
          then returns true; 
          If an int list element (rDesc type element) of the int list list (rDesc list) value is invalid (checked by using validRDesc function), 
          then returns false *)
       match xs with 
         | [] -> true 
         | y :: ys -> if (validRDesc y) then
                                            validElements ys
                                          else
                                            false
;;

(* Helper function that takes in a valid rDesc type (int list) value and 
   returns the minimum slots that the row or column description decpicted by rDesc type value needs *) 
let rec minSlots xs = 
       (* - When the list has multiple integer elements, recursively adds all the integer elements of the integer list and 
            1 for each gap between integer elements together and returns the result. 
          - When the list has only one integer element, then return that 1 integer element. 
          - When the list is empty, reutrns 0. *)
       match xs with 
         | [] -> 0
         | y :: [] -> y
         | y :: ys -> y + 1 + (minSlots ys)
;;

(* Helper function that takes in a valid rDesc list value (non-empty rDesc list value where every rDesc element in this rDesc list value is valid),  
   takes into account the minimum slot(s) needed by each rDesc element in the rDesc list, and returns the greatest minimum slot(s) 
   of the minimum slot(s) required by each rDesc element of the rDesc list *)
let rec greatestMinSlots xs = 
       (* Auxiliary function initialized with ys = xs being the current rDesc list and n = -1 being the current greatest minimum slots *) 
       let rec currGrtstMinSlots ys n = 
              (* Recursively checks the minimum slots required by each rDesc element in the rDesc list (using the minSlots function) and 
                 comparing them to their respective current greatest minimum slots n, keeping track of the current greatest greatest minimum slots n 
                 and finally return the final greatest minimum slots n *) 
              match ys with 
                | [] -> n 
                | z :: zs -> let currMin = minSlots z
                             in if currMin > n then
                                                 currGrtstMinSlots zs currMin
                                               else
                                                 currGrtstMinSlots zs n
       in currGrtstMinSlots xs (-1)
;;

(* validPict : pict -> bool *)
(* Function that takes in a pict type value and returns a true if its valid; returns a false if invalid. 
   Conditions that type pict values have to satisfy to be valid values: 
   1. Type pict values cannot be empty (cannot be empty list) 
   2. Type pict values must have the same number of elements (columns) in each row / list
   3. The rows / lists of the type pict values cannot be empty
*)
let validPict (pic: pict) =
      (* Satisfies condition #1: if type pict value is empty (empty list), then the value is invalid -> false *)
      if pic = [] then 
                    false
                  else
                    let x :: xs = pic 
                    (* Assigning the the length of the first list (row) of the list of type pict value to rowLength *) 
                    in let rowLength = len x
                       (* Satisfies condition #3: if the list of type pict value has an empty list (in this case if the 
                          first list of the list of type pict value is empty), then the value is invalid -> false *)  
                       in if rowLength = 0 then
                                             false
                                           else
                                             (* Satisfies condition #2: Auxiliary function to check if every list (row) in the list of type pict value
                                                has the same length as the length of the first list (row) of the list of type pict value,
                                                returns true if yes; otherwise false *) 
                                             let rec validRowLen l = 
                                                  match l with 
                                                    | [] -> true
                                                    | y :: ys -> if (len y) = rowLength then
                                                                                          validRowLen ys
                                                                                        else
                                                                                          false
                                             in validRowLen xs 
;;

(* validNondesc : nondesc -> bool *)
(* Function that takes in a nonDesc value and checks if the nonDesc value is valid or not, returns a true if valid; returns false if invalid
   Conditions that type nonDesc values have to satisfy to be valid values:
   1. The components (first or second or both) of the tuple of the nondesc value cannot be empty list(s) 
   2. All the rDesc elements of both the rDesc lists components of the tuple of the nondesc value have to be valid 
   3. The number of row(s) of the nonogram (implicitly mentioned by the number of elements of the first rDesc list component of the tuple of the nondesc value)
      has to be greater than or equal to the greatest minimum slots required by the list of column descriptions depicted by the second rDesc list component of the tuple 
      AND
      The number of column(s) of the nonogram (implicitly mentioned by the number of elements of the second rDesc list component of the tuple of the nondesc value)
      has to be greater than or equal to the greatest minimum slots required by the list of row descriptions depicted by the first rDesc list component of the tuple. 
*) 
let validNonDesc (nonoDesc: nondesc) = 
       (* Assigning the first and second rDesc list components of the tuple of the input nondesc value to a and b respectively *) 
       let (a, b) = nonoDesc
       in match a, b with
            (* Satisfies condition #1: if either the first component or the second component or both component of the tuple of the input nondesc value is/are empty, 
               then the input nondesc value is invalid -> false *)
            | [], _ -> false
            | _, [] -> false
            (* Satisfies condition #2: if the first or second or both rDesc list components of the tuple of the input nondesc value has/have invalid rDesc value(s)
               (checked using the validElements function), then the input nondesc value is invalid -> false *) 
            | a, b -> if (validElements a) && (validElements b) then 
                                                                  (* Satisfies condition #3: if The number of row(s) of the nonogram (implicitly mentioned by the number of elements of the first rDesc list component of the tuple of the nondesc value)
                                                                                             is smaller than the greatest minimum slots required by the list of column descriptions depicted by the second rDesc list component of the tuple (checked by
                                                                                             using the greatestMinSlots function)
                                                                                             OR/AND
                                                                                             if The number of column(s) of the nonogram (implicitly mentioned by the number of elements of the second rDesc list component of the tuple of the nondesc value)
                                                                                             is smaller than the greatest minimum slots required by the list of row descriptions depicted by the second rDesc list component of the tuple (checked by
                                                                                             using the greatestMinSlots function), 
                                                                                             then the input nondesc value is invalid -> false; otherwise the input nondesc value is valid -> true
                                                                  *)
                                                                  (greatestMinSlots a <= len b) && (greatestMinSlots b <= len a)
                                                                else
                                                                  false
;;

(* b (4 marks) *)

(* Helper function that takes in *)
let rec concatenate xs ys = 
       match xs with
         | [] -> ys
         | z :: zs -> z :: concatenate zs ys
;;

(* checkPict : nondesc -> pict -> bool *)
let checkPict = failwith "Not implemented"

(* c (5 marks) *)

(* nonSols1d : rdesc -> int -> bool list list *)
let nonSols1d = failwith "Not implemented"
