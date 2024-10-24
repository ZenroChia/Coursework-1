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
let validNondesc (nonoDesc: nondesc) = 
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

(* Helper function that takes in two lists xs and ys and returns xs concatenated to the front of ys in a list *) 
let rec concatenate xs ys = 
       match xs with
         | [] -> ys
         | z :: zs -> z :: concatenate zs ys
;;

(* Helper function that takes in a list and returns a list of lists with each of these lists containing 1 element from the original list xs 
   and that these lists remain the same order as the order of the original elements of list xs. For example: [1; 2; 3; 4; 5] -> [[1]; [2]; [3]; [4]; [5]] *)
let rec splitter xs = 
      (* Recursively encloses each element of list xs in a list and making sure these list-enclosed elements stay in their original order 
         and then finally enclosing these list-enclosed elements in a list before returning the result *)  
      match xs with
        | [] -> []
        | y :: ys -> [y] :: splitter ys 
;;

(* Helper function that takes an 'a list list xs and an 'a list ys of the same length, transforms ys into an 'a list list ys' using the splitter function, 
   concatenates each of the elements of xs to the front of each of the elements of ys' at the same position and putting these resulting lists in a list, 
   and then finally returning the resulting list of lists. E.g. merger [[1; 2]; [2; 3]; [3; 4]] [2; 3; 4] -> [[1; 2; 2]; [2; 3; 3]; [3; 4; 4]] *)  
let merger xs ys = 
       (* Transforms the list ys into an 'a list list by using the splitter function *) 
       let ys' = (splitter ys)
       (* Auxiliary function initialized with the 'a list lists ls = xs and rs = ys' *)
       in let rec merge ls rs = 
                 (* Recursively concatenates (using the concatenate function) each of the elements of xs to the front of each of the elements of ys' at the same position 
                    and enclosing these concatenated lists in a list, before returning the result *)
                 match ls, rs with
                   | [], [] -> []
                   | c :: cs, d :: ds -> (concatenate c d) :: (merge cs ds)
          in merge xs ys'
;;

(* Helper function that takes in a pict type value ( which describes the solution of picture using rows, with each row of the picture represented by each individual bool list of the pict type value)
   and returns a pict type value (which describes the same solution of picture using columns, with each column of the picture represented by each individual bool list of this resulting pict type value) *)
let colPictDesc (xs: pict) = 
      (* Assigns the head bool list element of the list of the input pict type value to x, and the rest of the body of the list of the input pict type value to xs *) 
      let x :: xs = xs
      (* Auxiliary function initialized with ys = xs (being the current remaining pict type list) and 
         res = (splitter x) (in which the splitter function is being used here, and res being the current resulting pict type list value) *) 
      in let rec mergeCol ys res = 
                (* Recursively adds each of the bool elements of the first bool list of the current remaining pict type list ys to the back of each of the bool list elements 
                   of the current resulting pict type value res at the same position (using the merger function) as the new current resulting pic type value res 
                   and then returning the final resulting pict type value res (which depicts the solution of the same picture using columns) *)
                match ys with
                  | [] -> res
                  | z :: zs -> (mergeCol zs (merger res z))
         in mergeCol xs (splitter x) 
;;

(* Helper function that takes in a non-empty bool list (representing a row or a column) and 
   returns an rdesc value which depicts the corresponding row/column description of the row/column (non-empty bool list) *) 
let actualDesc rowCol = 
       (* Auxiliary function initialized with xs = rowCol (being the current remaining bool list), acc = 0 (being the currently accumulated number of continuing true values of the same sequence)
          and res = [] (being the current resulting rdesc value of the numbers of currently encountered sequences of continuing true values) *) 
       let rec trueCountAcc xs acc res = 
            (* Recursively counts the number of continuing sequences of true values and in the process recursively updating the xs with the remaining bool list, 
               acc with the currently accumulated number of continuing true values of the same sequence and 
               res with the current/latest resulting rdesc value of the numbers of currently encountered sequences of continuing true values and then returns 
               the final resulting rdesc value of the numbers of the final encountered sequences of continuing true values *)
            match xs with 
              | [] -> res (* could ommit since will never happen (since the input value will always be non-empty list because of how the main function uses this function) *)
              | x :: [] -> if x = true then
                                         concatenate res [acc + 1]
                                       else
                                         res
              | x :: y :: ys -> if x = false then
                                               trueCountAcc (y :: ys) acc res
                                             else
                                               if y = true then
                                                             trueCountAcc (y :: ys) (acc + 1) res
                                                           else 
                                                             trueCountAcc (y :: ys) 0 (concatenate res [acc + 1])
       in trueCountAcc rowCol 0 []
;;

(* Helper function that takes in a type pict value (either a row-based picture value or a column based picture value) and an rdesc list (int list list) value of the same length and 
   checks if each bool list element of the type pict value matches the corresponding rdesc value description at the same position in the rdesc list, returns a true if yes; false otherwise *)
let rec matchRowColDesc rowColPic desc = 
       (* Recursively converts the bool list values of the input type pict value into their corresponding rdesc (description) value (using actualDesc function) and 
          checks if these corresponding rdesc values match with the rdesc values at the same position of the input rdesc list (int list list) value, 
          returns true if all of them match; returns false if one of them does not match *)
       match rowColPic, desc with
         | [], [] -> true
         | x :: xs, y :: ys -> if (actualDesc x) = y then
                                                       matchRowColDesc xs ys
                                                     else
                                                       false
;;

(* checkPict : nondesc -> pict -> bool *)
(* Function that takes in a picture and a nonogram description, and checks whether the picture matches the description, returns true if yes; returns false otherwise *)                           
let checkPict nonoDesc pic = 
       (* Use of validNonDesc and validPict functions to check if the input nondesc type value and pict type value are valid values or not, 
          returns false (as an error code since the use of library functions is not alowed in this question) if the input nondesc type value and/or the pict type value are/is invalid *)
       if (validNonDesc nonoDesc) && (validPict pic) then
                                                       let (a, b), c :: _, row2 = nonoDesc, pic, (len pic)
                                                       in let row1, col1, col2 = (len a), (len b), (len c) 
                                                          (* Ensures that the dimension of the picture described by the the input nondesc value is 
                                                             the same as the dimension desccribed by the input pict value, if not (if either the number of rows 
                                                             described by the nondesc value and the pict value is not the same or the numer of columns described by 
                                                             the nondesc value and the pict value is not the same or both), then return false (as an error code) *)
                                                          in if (row1 = row2) && (col1 = col2) then
                                                                                                 (* Use of colpictDesc function to convert the input row-based pict type value into the equivalent column-based pict type value *)
                                                                                                 let colPic = colPictDesc pic
                                                                                                 (* Use of matchRowColDesc function to check if the input row-based pict type value and the column-based pict type value match respectively with 
                                                                                                    the list of row descriptions and the list of column descriptions depicted by the first and second rdesc list (int list list) component of the input nondesc value (tuple), 
                                                                                                    returns true if and only if both of them match with their corresponding descriptions; returns false otherwise *)
                                                                                                 in (matchRowColDesc pic a) && (matchRowColDesc colPic b)
                                                                                               else
                                                                                                 false
                                                     else 
                                                       false
;;

(* c (5 marks) *)

(*
We do not need to purposely define the number of cells in a row in a two-dimensional case becasue in a two-dimensional case, 
the nondesc type (for two-dimensional nonogram description) and its valid values (tuples with the first element being a list 
that contains lists of row descriptions and the second element being a list that contains lists of column descriptions) will
implicitly describe the dimensions of the 2D nonogram. To break it down, the number of row description lists inside the list 
of the first element of the tuple value of type nondesc describes the number of rows that the nonogram has; while the number of 
column description lists inside the list of the second element of the same tuple value of type nondesc describes the number of
columns that the nonogram has. Combining these two aspects together gets us the exact dimension of the nonogram. Hence, 
there is no need to define the number of cells in a row for a two-dimensional nonogram. 
*)

(* Helper function that takes in an integer value n and returns a bool list of true value(s) of length n *)  
let rec fillTrue n = 
       (* Recursively adds true values into the list until the list has n true value(s), then return that resulting bool list of true value(s) *)
       match n with
         | 0 -> []
         | _ -> true :: fillTrue (n - 1)
;;

(* Helper function that takes in an integer value n and returns a bool list of false value(s) of length n *)
let rec fillFalse n = 
       (* Recursively adds false values into the list until the list has n false value(s), then return that resulting bool list of false value(s) *)
       match n with 
         | 0 -> []
         | _ -> false :: fillFalse (n - 1)
;;

(* Helper function that takes in an rdesc value (row description) and returns a bool list of minimum length that follows the specified row description
   E.g. fillup [1; 3]-> [true; false; true; true; true] *)
let rec fillUp xs = 
       (* Recursively constructs the bool list of minimum length that follows the spcified row description (input rdesc value) (using the concatenate and fillTrue functions), 
          and returns the final resulting bool list *)  
       match xs with
         | [] -> []
         | y :: [] -> fillTrue y
         | y :: ys -> concatenate (concatenate (fillTrue y) [false]) (fillUp ys)
;;

(* Helper function that takes in a one-arg-function f and a list xs and returns a list with each element in it being the result of function f applied to each element of original list xs *)
let rec map f xs = 
       (* Recursively applies the fuction f to each element of xs until the resulting list contains the results of the function f applied to every element of xs, then returns the resulting list *)
       match xs with
         | [] -> [] 
         | y :: ys -> (f y) :: map f ys
;;

(* Helper function that takes in an integer n (specified number of consecutive true value(s)) and 
   an integer variation (the number of 0-based variation(s) required for the specified number n of consecutive true value(s)) 
   and returns a bool list list containing all the (specified "variation") variation(s) of the specified number n of consecutive true value(s). 
   E.g. prefix 3 2 -> [[false; false; true; true; true; false]; [false; true; true; true; false]; [true; true; true; false]] *)
let rec prefix n variation =
       (* Recursively constucts the lists of all "specified variation" variation(s) of the specified number n of consecutive true values (using fillTrue, concatenate and fillFalse functions), 
          putting theses lists in a list, and finally returning the resulting bool list list *) 
       match variation with
         | 0 -> concatenate (fillTrue n) [false] :: []
         | v -> concatenate (fillFalse v) (concatenate (fillTrue n) [false]) :: prefix n (variation - 1)
;;

(* nonSols1d : rdesc -> int -> bool list list *)
(* Function that takes in a description for a single row and the number of cells in the row, and produces a list of all the possible solutions, 
   each of which is encoded as a list (bool list list) *)
let rec nonSols1d (desc: rdesc) noCells = 
      (* Ensures that: 
         1. The input noCells value (which describes how many cells in a row) is greater than or equal to 0 and 
         2. The input rdesc value desc is a valid rdesc value (by using the validRDesc function), 
         returns [[false]] (as an error code since library functions cannot be used here) if at least one of the conditions is not met 
      *) 
      if noCells < 0 || not (validRDesc desc) then 
                                                [[false]]
                                              else       
                                                (* Use of minSlots function to calculate the minimum slots required by the rdesc type value (row description) *)           
                                                match (minSlots desc) with
                                                  (* When the minimum slots required by the row description is 0, then create a bool list of false values of length noCells (specified number of cells in the row) 
                                                     using the fillFalse function, enclosing the created bool list in a list before returning the resulting bool list list *)  
                                                  | 0 -> [fillFalse noCells]
                                                  (* If the minimum slots required by the row description is equal to the the specified number of cells in the row (noCells), then create a bool list of minimum 
                                                     length (of the same length as the specified number of cells in the row) that follows the row description using the fillUp function, enclosing the created
                                                     bool list in a list before returning the resulting bool list list *) 
                                                  | x when (x = noCells) -> [fillUp desc]
                                                  (* If the minimum slots required by the current row description is less than the current specified number of cells in the row (noCells) but greater than 0, 
                                                     recursively constructs all possible bool lists of length (current noCells) that follow the current specified row description: 
                                                      - First, we calculate the number of prefix true value sequence (first element of the current rdesc value) variations by subtracting 
                                                        the minimum slots (calculated using minSlots function) required by the current rdesc value (row description) from the current total number of cells in the row (noCells).
                                                  *)
                                                  | x when (x < noCells && x > 0) -> let variationCount = noCells - (minSlots desc)
                                                                                     in let a :: b = desc 
                                                                                        (* Generates a list of all current prefix variations using the prefix function *)
                                                                                        in let prefixes = if b = [] then 
                                                                                                                      (* If the current row description (rdesc value) has only 1 element, since using the prefix function will always generate variations that end with a false value at the back of each of the variation, 
                                                                                                                         and since if there is only 1 element in the current row description, it means that 1 of the prefix variations has no false value at the back of it (e.g. [[false; false; true]], as this variation 
                                                                                                                         essentially fills up all the current cells in the row), concatenates using the concatenate function this specific variation (that has no false value at the back of it) with 
                                                                                                                         the rest of the prefix variation(s) generated using the prefix function 
                                                                                                                      *) 
                                                                                                                      concatenate [(concatenate (fillFalse variationCount) (fillTrue a))] (prefix a (variationCount - 1))  
                                                                                                                    else
                                                                                                                      prefix a variationCount
                                                                                           (* Auxiliary function with ls being the current list of remaining prefix variations *) 
                                                                                           in let rec iterator ls = 
                                                                                                     (* Recursively finds the sub-solutions for each prefix variation in the prefix variations list, 
                                                                                                        concatenates the corresponding sub-solution(s) of each prefix variation to the back of each prefix variation themselves using the map and concatenate function, 
                                                                                                        and then concatenates all these solutions together in a list using the concatenate function, 
                                                                                                        and then finally returns the this resulting bool list list containing all possible solutions given the row description (rdesc value) and the number of cells in the row (noCells) 
                                                                                                        The len function is also used here to calculate the length of the current prefix variation in order to calculate the current number of remaining free cells of the row by subtracting the length of 
                                                                                                        the the current prefix variation from the current number of cells in the row *)
                                                                                                     match ls with
                                                                                                       | [] -> []
                                                                                                       | c :: cs -> concatenate (map (fun x -> concatenate c x) (nonSols1d b (noCells - (len c)))) (iterator cs)
                                                                                              in iterator prefixes 
                                                  
                                                  (* If the minimum slots required by the input rdesc type value (row description) is greater than the input noCells (number of cells in the row), 
                                                     then returns [[false]] as an error code *) 
                                                  | x when (x > noCells) -> [[false]]
;;
