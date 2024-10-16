(** Question 1 **)

(* a *)

(* Helper function in which (take n xs) returns a list of the first n element(s) of the list xs *)
let rec take n xs =
      match n, xs with
          | 0, _ -> []
          | _, [] -> []
          | _, x :: xs -> x :: take (n - 1) xs
;;

(* Helper function in which (drop n xs) returns a list of the last ((number of elements of xs) - n) element(s) of the list xs *)
let rec drop n xs =
      match n, xs with
         | 0, _ -> xs
         | _, [] -> []
         | _, x :: xs -> drop (n - 1) xs
;;

(* Helper function in which (append xs ys) returns a single list of the elements of the list xs (in original sequence) appended to 
   the elements of the list ys (in original sequence) *)
let rec append xs ys =
      match xs with
         | [] -> ys
         | x :: xs -> x :: append xs ys
;;

(* Helper function in which (len xs) returns the number of elements / length of the list xs *)
let rec len xs =
      match xs with
         | [] -> 0
         | x :: xs -> 1 + len xs
;;

(* shiftL : int -> 'a list -> 'a list *)
(* The function that takes in two arguments n and xs in which n is the number of space(s) to be shifted left and xs is the list to be 
   left shifted and returns the list xs shifted to the left by n space(s) *) 
let shiftL n xs =
       let length = len xs
       (* Assigning the actual left shift space value to the variable shiftSpaceAct such that when the list xs is an empty list, 
          shiftSpaceAct will be assigned a original value of n; when the list is not empty, shiftSpaceAct will be assigned the value of (n modulus (the length of the list xs)), 
          since shifting xs to the left by n space(s) is also equivalent to shifting xs to the left by (n modulus (the length of xs)) space(s) *)  
       in let shiftSpaceAct = if (length = 0) then 
                                                n
                                              else 
                                                (n mod length)
          (* Appends the last ((length of xs) - shiftSpaceAct) element(s) of xs to the first (shiftSpaceAct) element(s) of xs into a single list so that the list xs appears 
             left shifted by (shiftSpaceAct) space(s) *) 
          in append (drop shiftSpaceAct xs) (take shiftSpaceAct xs)
;;

(* shiftR : int -> 'a list -> 'a list *)
(* The function that takes in two arguments n and xs in which n is the number of space(s) to be shifted right and xs is the list to be right shifted and returns the list xs shifted to the right by n space(s) *) 
let shiftR n xs =
       let length = len xs
       (* Assigning the actual right shift space value to the variable shiftSpaceAct such that when the list xs is an empty list, shiftSpaceAct will be assigned a original value of n; when the list is not empty, 
          shiftSpaceAct will be assigned the value of (n modulus (the length of the list xs)), since shifting xs to the right by n space(s) is also equivalent to 
          shifting xs to the right by (n modulus (the length of xs)) space(s) *)  
       in let shiftSpaceAct = if (length = 0) then 
                                                n
                                              else 
                                                (n mod length)
          (* Appends the last (shiftSpaceAct) element(s) of xs to the first ((length of xs) - shiftSpaceAct) element(s) of xs into a single list so that the list xs 
             appears right shifted by (shiftSpaceAct) space(s) *) 
          in append (drop (length - shiftSpaceAct) xs) (take (length - shiftSpaceAct) xs)
;;

(* 
Solution explanation: 

For the function (shiftL n xs), which takes two arguments n and xs where xs is a list and n is the number of integer space(s) to left-shift the list xs) to work, 
assuming if n is smaller than the length of xs, we first need to extract the first n element(s) of the list xs as well as the last ((length of xs) - n) element(s) of the list xs. 
Once thy are extracted, We then need to append the last ((length of xs) - n) element(s) of the list xs to the front of the first n element(s) of the list xs. 
The resulting appended list will then appear to be shifted to the left by n integer places. To do this, I first defined several helper functions 
such as the (take n xs) function which extracts the first n elements of the list xs and returns them in a list in their original order, 
the (drop n xs) function which takes the last ((length of xs) - n) element(s) of the list xs and returns them in a list in their original order, 
the (append xs ys) function which takes two lists xs and ys, appends xs to the front of ys as a single list and returns that list and 
the function (len xs) which takes the list xs and returns the calculated integer length / number of elements of the list xs. Using these helper functions, 
I then start defining the actual (shiftL n xs) function: I first let a variable "length" be assigned the value of the length of xs (using the (len xs) helper function), 
then I assigned the "actual shift space" value to the variable "shiftSpaceAct", in which when length is 0 (xs is empty) the variable "shiftSpaceAct" gets assigned the original value of n; 
when length is not 0 (xs is not empty), the variable "shiftSpaceAct" gets assigned the value (n mod (length of xs)), 
since shifting xs to the left by n spaces is always equivalent to shifting xs to the left by (n mod (length of xs)) spaces, 
this is to ensure that the value of "shiftSpaceAct" always stay within 0 to the length of xs (inclusive of n and the length of xs) especially when the input n is greater than the length of xs to ease up computations later. 
Finally, I extracted the first "shiftSpaceAct" element(s) from the list xs and also extracted the last ((length of xs) - "shiftSpaceAct") elements from the list xs 
while maintaining their orders in the process (using the (take n xs) and (drop n xs) helper function) and appended the first "shiftSpaceAct" element(s) of the list xs 
to the back of the last ((length of xs) - "shiftSpaceAct") element(s) of the list xs (using the (append xs ys) helper function). The resulting list returned as a result of this function (isShiftedL n xs) is 
the list xs left-shifted by n integer spaces. 

As For the function (shiftR n xs), which takes two arguments n and xs where xs is a list and n is the number of integer space(s) to right-shift the list xs) to work, 
assuming if n is smaller than the length of xs, we first need to extract the first ((length of xs) - n) element(s) of the list xs as well as the last n element(s) of the list xs. 
Once they are extracted, We then need to append the last n element(s) of the list xs to the front of the first ((length of xs) - n) element(s) of the list xs. 
The resulting appended list will then appear to be shifted to the right by n integer places. To do this, with the help of the previously defined helper functions, 
I started defining the actual (shiftR n xs) function: I first let a variable "length" be assigned the value of the length of xs (using the (len xs) helper function), 
then I assigned the "actual shift space" value to the variable "shiftSpaceAct", in which when length is 0 (xs is empty) the variable "shiftSpaceAct" gets assigned the original value of n; 
when length is not 0 (xs is not empty), the variable "shiftSpaceAct" gets assigned the value (n mod (length of xs)), 
since shifting xs to the right by n spaces is always equivalent to shifting xs to the right by (n mod (length of xs)) spaces, 
this is to ensure that the value of "shiftSpaceAct" always stay within 0 to the length of xs (inclusive of n and the length of xs) 
especially when the input n is greater than the length of xs to ease up computations later. 
Finally, I extracted the first ((length of xs) - "shiftSpaceAct") element(s) from the list xs and also extracted the last "shiftSpaceAct" elements from the list xs 
while maintaining their orders in the process (using the (take n xs) and (drop n xs) helper function) and appended the first ((length of xs) - "shiftSpaceAct") element(s) of the list xs 
to the back of the last "shiftSpaceAct" element(s) of the list xs (using the (append xs ys) helper function). 
The resulting list returned as a result of this function (isShiftedL n xs) is the list xs right-shifted by n integer spaces. 

Number of recursive calls depending on the two arguments n and xs: 

For (shiftL n xs), the first part of its operation involves using the helper function (len xs) to calculate the length of xs. In this operation, the number of recursive calls depend on xs, 
where the helper function (len xs) do x recursive calls where x = the length of xs. The coming parts of the function’s operations involve using the (append xs ys), (take n xs) and (drop n xs) helper functions to 
append the extracted first n elements of the list xs to the back of the last ((length of xs) – n) elements of the list xs (where the n here should be smaller than or equal to the length of xs). 
In these operations, the number of recursive calls will depend on n and xs, where the helper functions (take n xs) and (drop n xs) both do n recursive calls in each of their operations 
whereas the helper function (append xs ys) will do x recursive calls in worst case scenario where x = the length of xs. Therefore, the number of recursion calls in the function (shiftL n xs) depends on 
the two arguments n and xs in such a way that the number of recursion calls of (shiftL n xs) is proportional to n and the length of xs. 

For (shiftR n xs), the first part of its operation involves using the helper function (len xs) to calculate the length of xs. In this operation, the number of recursive calls depend on xs, 
where the helper function (len xs) do x recursive calls where x = the length of xs. The coming parts of the function’s operations involve using the (append xs ys), (take n xs) and (drop n xs) helper functions to 
append the extracted first ((length of xs) – n) elements of the list xs to the back of the last n elements of the list xs (where the n here should be smaller than or equal to the length of xs). 
In these operations, the number of recursive calls will depend on n and xs, where the helper functions (take n xs) and (drop n xs) both do n recursive calls in each of their operations 
whereas the helper function (append xs ys) will do x recursive calls in worst case scenario where x = the length of xs. Therefore, the number of recursive calls in the function (shiftR n xs) depends on 
the two arguments n and xs in such a way that the number of recursive calls of (shiftR n xs) is proportional to n and the length of xs. 

Hence, the number of recursive calls in both the (shiftL n xs) and (shiftR n xs) functions depend on the two arguments n and xs 
in such a way that the number of recursive calls of both the functions (shiftL n xs) and (shiftR n xs) is proportional to n and the length of xs. 
*)

(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
(* The function that takes in two lists xs and ys as inputs and checks if ys is equal to xs left-shifted by some integer space(s) n, 
   returns a (true, n) if ys is equal to xs left-shifted by n integer space(s); (false, -1) if ys always not equal xs left-shifted by any integer space(s) *)
let isShiftedL xs ys =
       let length = len xs
       (* If the lists ys and xs have different lengths, there is absolutely no way to left-shift xs to yield ys, so always reuturn a (false, -1) in this case *) 
       in if length != len ys then 
                                (false, -1)
                              (* If the lists xs and ys are of the same length, defines an internal function shiftLNum which takes in arguments ls, rs and n in which ls and rs are 
                                 the lists and n is the number of left-shift space(s) the list ls (from the first recursion) has made to achive the current input list ls. 
                                 These arguments are initalized such that ls = xs, rs = ys and n = 0 *)
                              else 
                                let rec shiftLNum ls rs n =
                                       (* If n = the length of xs such that ls (from the first recursion) is left-shifted for (n = the length of xs) times and it still does not match rs, 
                                          returns a (false, -1) since every left-shift scenario of the first recursion ls has been attempted to match with rs and failed. Special case when ls and rs are both [], 
                                          where the initial n = 0 is equal to the length of xs but the current ls and rs are equal, proceeds to the else clause where it will result in (true, 0) *)
                                       if n = length && ls != rs then 
                                                                   (false, -1) 
                                                                 (* If n is still not equal to the length of xs, compares the lists ls with rs, returns (true, n) if ls = rs; Otherwise (if ls != rs), 
                                                                    recrusively calls shiftLNum with updated arguments such that ls is shifted to the left by 1 space as the new ls and n incremented by 1 unit as the new n *)
                                                                 else 
                                                                   match (ls = rs) with 
                                                                     | true -> (true, n)
                                                                     | false -> shiftLNum (shiftL 1 ls) rs (n + 1)
                                in shiftLNum xs ys 0
;;