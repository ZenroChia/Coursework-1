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
let parseCard = failwith "Not implemented"

(* c (4 marks) *)

(* winner : suit option -> card list -> int *)
let winner = failwith "Not implemented"
