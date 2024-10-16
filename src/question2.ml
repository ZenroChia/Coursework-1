(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)
(* Defining the type suit as character type *)
type suit = char;;

(* Defining the type card as a tuple of integer and suit types *) 
type card = int * suit;;

(*
Design choice explanation: 
I defined my type suit to be of character type (represented the suits as the characters, with 'S', 'H', 'D' and 'C' being the only valid suit values while all other suit values are invalid suits) because since the four suits have different initials (S for Spades, H for Hearts, D for Diamonds and C for Clubs), these valid suits can be represented easily, efficiently, and precisely by different single characters 'S', 'H', 'D' and 'C'. This design allows for an easy and straightforward pattern-matching especially when checking for a valid suit where only 'S', 'H', 'D', and 'C' are valid suit values, in which the suit type value (char) can be easily matched with one of the 4 valid suit values to see if the suit type value is a valid suit or not. On the other hand, this design can also facilitate for an easier suit parsing where String.get function can be used to easily and precisely convert the string representation of suits to my suit type representation of suits (e.g. "H" -> 'H'). 

I defined my type card to be a tuple with 2 elements with the first element being an integer type (representing the card rank) and the second element being an suit type (representing the card suit) such that only integer values from 2 to 14 (including 2 and 14) and suit values of either 'S', 'H', 'D' or 'C' make up a valid card, invalid card otherwise. I designed it this way because the tuple can easily and precisely represent the 2 elements (rank and suit) of a card. The rank of a card, represented by the integer part (first part) of the tuple, is represented in this way: 2 represents rank 2 of a card, 3 represents rank 3 of a card, and it goes all the way up to 11 representing rank Jack of a card and eventually up to 14 representing rank Ace of a card, for a representing a valid rank of a card. This design ensures that the weightages of the card ranks can be precisely and easily identified and compared, with rank 2 (represented by integer 2) being the smallest rank 
while rank Ace (represented by integer 14) being the greatest rank (implied by the description of question 2 "Consider a standard deck of 52 cards, 2 through ace in each of four suits..." ). This aspect of the design is particularly useful when deciding the winner in part C of this question, when a list of cards contain multiple cards of the same winning suit (identified from the second part of the tuple of the card type value) with different ranks (identified from the first part of the tuple of the card type value), where these card ranks can be easily and precisely identified and compared with each other to get a winner. 
*)

(* validSuit : suit -> bool *)
(* Function that takes a suit type value and returns a true if the input value is a valid suit; returns a false if otherwise *) 
let validSuit x = 
       (* Only the suit type values 'S', 'H', 'D' and 'C' are valid suits -> returns true; otherwise returns false *) 
       match x with 
         | 'S' | 'H' | 'D' | 'C' -> true
         | _ -> false
;;

(* validCard : card -> bool *)
(* Function that takes a card type value and returns a true if the input is a valid card; returns false if otherwise *) 
let validCard (x: card) = 
       let (a, b) = x
       (* Since card type is "int * suit", where int represents the card rank and suit represents card suit. 
          Only card values with int value between 2 to 14 (Including 2 and 14) and 
          suit value of either 'S', 'H', 'D', 'C' are valid cards -> returns true; otherwise returns false *) 
       in match (validSuit b), a with 
            (* Use of validSuit function to determine if the suit value of the card value is valid or not *)  
            | true, a when a > 1 && a < 15 -> true 
            | _, _ -> false
;;

(* b (3 marks) *)

(* Helper function that takes in the string representation of card suit and determines if the string is a valid card suit:
   Returns true if the entered string representation of card suit is a valid card suit ("C", "D", "H" or "S"); returns false if otherwise *)
let validSuitIn x = 
      match x with
        | "C" | "D" | "H" | "S" -> true 
        | _ -> false
;;
 
(* Helper function that takes in a string representation of card rank and determines if the string is a valid card rank: 
   Returns true if the entered string representation of card rank is a valid card rank (From "A" to "9"); returns false otherwise *) 
let validRankIn x = 
      match x with 
        | "A" | "K" | "Q" | "J" | "T" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9" -> true 
        | _ -> false
;;

(* Helper function that takes in the string representation of card rank and translates it to its equivalent integer representation 
   of the card type representation, e.g. "2" -> 2, "J" -> 11, "A" -> 14 *) 
let rankTranslation x = 
       (* Assigns a list of valid string rank values in a specific sequence from "2" to "A" to "ranks" *) 
       let ranks = ["2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "T"; "J"; "Q"; "K"; "A"]
       (* Auxiliary function initialized with the input string representation of rank, "ranks" and integer 2, 
          with 2 being the integer representation of the first element ("2") of "ranks" *) 
       in let rec translate y ys n = 
                match ys with 
                  | [] -> failwith "Invalid rank input: please enter A for ace, K for king, Q for queen, J for jack, T for ten or a digit from the range 2–9 for the matching numerical value"
                  (* Recursively finds the element in "ranks" list that matches with the input string representation of card rank 
                     with each recursive call incrementing n by 1 to represent the integer representation of the current first element of
                     the updated list, and then finally returns n *) 
                  | z :: zs -> if y = z then 
                                          n
                                        else 
                                          translate y zs (n + 1)
          in translate x ranks 2
;;

(* parseSuit : string -> suit *)
(* Function that takes in the string representation of a suit and converts it to its equivalent suit type representation *) 
let parseSuit x = 
       (* Use of validSuitIn function to determine if the input string representation of suit is a valid suit, 
          raise an error with failwith if invalid *)
       if (validSuitIn x) then 
                            (* Use of String.get function to convert string representation of suit to its equivalent suit type 
                               representation (e.g. "C" -> 'C') if the  input string representation of suit is valid *) 
                            String.get x 0
                          else
                            failwith "Invalid suit input: please enter C for Clubs, D for Diamonds, H for Hearts or S for Spades"
;;

(* parseCard : string -> card *)
(* Function that takes in the string representation of a card and converts it to its equivalent card type representation *) 
let parseCard x = 
        (* Use of String.sub function to extract the first and last part of the input string as string, and then assign them to variable 
           "r" and "s" respectively, with "r" = string representation of card rank and "s" = string representation of card suit *) 
        let r, s = (String.sub x 0 1), (String.sub x 1 1)
        (* Use of validRankIn and validSuitIn functions to determine if "r" and "s" are valid rank and suit respectively *)
        in match (validRankIn r), (validSuitIn s) with 
             (* Usage of rankTranslation and String.get functions to convert "r" and "s" into their equivalent integer and suit type 
                of the card type, i.e. converts the string representation of the card to its equivalent card type representation 
                if both "r" and "s" are valid rank and suit *) 
             | true, true -> (((rankTranslation r), (String.get s 0)): card)
             (* Raise error accordingly when either "r" or "s" is not a valid rank or suit or when both "r" and "s" 
                are not valid rank and suit *)  
             | false, true -> failwith "Invalid rank input: please enter A for ace, K for king, Q for queen, J for jack, T for ten or a digit from the range 2–9 for the matching numerical value"
             | true, false -> failwith "Invalid suit input: please enter C for Clubs, D for Diamonds, H for Hearts or S for Spades"
             | false, false -> failwith "Invalid suit and rank input: please enter A for ace, K for king, Q for queen, J for jack, T for ten or a digit from the range 2–9 for the matching numerical value for a valid rank and C for Clubs, D for Diamonds, H for Hearts or S for Spades for a valid suit"
;;

(* c (4 marks) *)

(* Helper function that takes in a suit type value and a card list, returns true if one of the card type elements of the card list
   contains the suit type value that matches the input suit type value; returns false if all card type elements of the card list
   do not contain the input suit type value *) 
let rec suitInList (x: suit) (xs: card list) = 
      match xs with
        | [] -> false
        | y :: ys -> let (_, b) = y 
                     in if b = x then 
                                   true
                                 else
                                   suitInList x ys
;;

(* Helper function that takes in a trump suit option x and the card list xs and returns the suit that that determines 
   the winner among the card list *) 
let winningSuit x xs = 
      (* Assigns suit type value of the first/lead card element of the card list to "b" and ignores the rest of the card list 
         since we only care about the suit of the first/lead card of the card list *) 
      let (_, b) :: _ = xs
      in match x with 
           (* If trump suit entered is None, winning suit is "b" *) 
           | None -> b
           (* Use of validSuit function to determine if the input trump suit value is a valid suit: 
              returns the invalid trump suit value if the input trump suit is invalid, error handling will be demonstrated
              in the main function *) 
           | Some y -> if (validSuit y) then
                                          (* If the input trump suit is valid, use of suitInList function to determine if the input 
                                             trump suit is present in one of the card elements of the input card list, returns the 
                                             input trump suit value if present; returns "b" (lead suit) if not present *) 
                                          if (suitInList y xs) then
                                                                 y
                                                               else
                                                                 b
                                         else
                                           y
;;

(* winner : suit option -> card list -> int *)
(* Function that takes in a trump suit Option x and a card list xs and returns the integer 0-based index of the winner from the card list *)
let winner x xs = 
      (* Returns -1 (integer error code, to signify an error since Library functions (failwith) cannot be used in this question) 
         if the input card list is empty *) 
      if xs = [] then 
                   -1
                 else 
                   (* Auxiliary function initialized with wSuit = winning suit, wIndexRank = (0, 0) with the first tuple element being the current index of 
                      the winning card player while the second element being the rank of the current winning card, currIndex = 0 (current index of 
                      the first card element of the current remaining card list), and cardList = the input card list x *) 
                   let rec winnerIndex wSuit wIndexRank currIndex cardList= 
                        (* Use of validSuit function to determine if wSuit is a valid suit, returns -1 if the wSuit is an invalid suit *) 
                        if (validSuit wSuit) then
                                               match cardList with
                                                 (* Returns the index of the current winning card player if the current card list is empty, i.e. all the 
                                                    card elements of the input card list have been checked for winning the card game *) 
                                                 | [] -> let (a, _) = wIndexRank
                                                         in a
                                                 (* Use of validCard function to determine if the first card element y of the current card list is a valid card
                                                    returns -1 if y is an invalid card *)
                                                 | y :: ys -> if (validCard y) then 
                                                                                 (* Checks if the first card element y of the current card list is the 
                                                                                    current winning card: If yes, recursively calls the auxiliary function with 
                                                                                    updated parameters such that wIndexRank is updated with the index 
                                                                                    and rank of the current winning card; If no, recursively calls the auxiliary 
                                                                                    function with updated parameters such that wIndexRank remains the same value
                                                                                    as the previous recursive call *)
                                                                                 let (a, b) = y 
                                                                                 in if b = wSuit then
                                                                                                   let (_, c) = wIndexRank 
                                                                                                   in if a > c then
                                                                                                                 winnerIndex wSuit (currIndex, a) (currIndex + 1) ys
                                                                                                               else
                                                                                                                 winnerIndex wSuit wIndexRank (currIndex + 1) ys
                                                                                                 else 
                                                                                                   winnerIndex wSuit wIndexRank (currIndex + 1) ys
                                                                               else 
                                                                                 -1
                                             else
                                               -1
                   in winnerIndex (winningSuit x xs) (0, 0) 0 xs
;;

(* Optional additional function, for your convenience of converting a card list of string representations of cards
   into a card list of card type representation of cards (e.g. ["AS"; "KC"; "6H"] -> [(14, 'S'); (13, 'C'); (6, 'H')] *)
let rec string2CardList xs = 
      match xs with
        | [] -> []
        | y :: ys -> parseCard y :: string2CardList ys
;;
