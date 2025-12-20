(* CSE341, HW3 Provided Code *)

exception NoAnswer

datatype pattern = WildcardP
                 | VariableP of string
                 | UnitP
                 | ConstantP of int
                 | ConstructorP of string * pattern
                 | TupleP of pattern list

datatype valu = Constant of int
              | Unit
              | Constructor of string * valu
              | Tuple of valu list

			      
(*
   - f1 : fn (unit -> int)
   - f2 : fn (string -> int)
   g applies (recursively if needed) f1 on each WildcardP and f2 on each VariableP of a pattern.
   g return an int.
   
*)
fun g f1 f2 p =
    let 
        val r = g f1 f2 
    in
        case p of
            WildcardP         => f1 ()
          | VariableP x       => f2 x
          | ConstructorP(_,p) => r p
          | TupleP ps         => List.foldl (fn (p,i) => (r p) + i) 0 ps
          | _                 => 0
    end

(**** for the challenge problem only ****)

datatype typ = AnythingT
             | UnitT
             | IntT
             | TupleT of typ list
             | DatatypeT of string

(**** you can put all your code here ****)

(* Write a function only_lowercase that takes a string list and returns a string list that has only
the strings in the argument that start with an lowercase letter. Assume all strings have at least 1
character. Use List.filter, Char.isLower, and String.sub to make a 1-2 line solution. *)
val only_lowercase = List.filter (fn x => Char.isLower(String.sub(x, 0)));

(* Write a function longest_string1 that takes a string list and returns the longest string in the
list. If the list is empty, return "". In the case of a tie, return the string closest to the beginning of the
list. Use foldl, String.size, and no recursion (other than the implementation of foldl is recursive). *)
val longest_string1 = List.foldl (fn (x, acc) => if String.size(x) > String.size(acc) then x else acc) "";

(* Write a function longest_string2 that is exactly like longest_string1 except in the case of ties
it returns the string closest to the end of the list. Your solution should be almost an exact copy of
longest_string1. Still use foldl and String.size. *)
val longest_string2 = List.foldl (fn (x, acc) => if String.size(x) >= String.size(acc) then x else acc) "";

(* Write functions longest_string_helper, longest_string3, and longest_string4 such that:
   • longest_string3 has the same behavior as longest_string1 and longest_string4 has the
   same behavior as longest_string2.
   • longest_string_helper has type (int * int -> bool) -> string list -> string
   (notice the currying). This function will look a lot like longest_string1 and longest_string2
   but is more general because it takes a function as an argument.
   • If longest_string_helper is passed a function that behaves like > (so it returns true exactly
   when its first argument is stricly greater than its second), then the function returned has the same
   behavior as longest_string1.
   • longest_string3 and longest_string4 are defined with val-bindings and partial applications
   of longest_string_helper. *)
fun longest_string_helper pred xs = List.foldl (fn (a, b) => if pred(a, b) then a else b) "" xs;
val longest_string3 = longest_string_helper (fn (a, b) => String.size(a) > String.size(b));
val longest_string4 = longest_string_helper (fn (a, b) => String.size(a) >= String.size(b));

(* Write a function longest_lowercase that takes a string list and returns the longest string in the
list that begins with an lowercase letter, or "" if there are no such strings. Assume all strings have at
least 1 character. Use a val-binding and the ML library’s o operator for composing functions. Resolve
ties like in problem 2. *)
val longest_lowercase = longest_string3 o only_lowercase;


(* Write a function caps_no_X_string that takes a string and returns the string that is like the
input except every letter is capitalized and every “x” or “X” is removed (e.g., “aBxXXxDdx” becomes
“ABDD”). Use a val binding, ML’s o operator, 2–3 library functions in the String module, 1 in the
Char module, and 1–2 in the List module. Browse the module documentation to find the most useful
functions. Note ML has strange syntax for character literals, e.g., #"A". *)
val caps_no_X_string =
    String.implode o List.filter (fn c => c <> #"X") o List.map (fn c => Char.toUpper c) o String.explode;

(* Write a function first_answer of type (’a -> ’b option) -> ’a list -> ’b (notice the 2 arguments are curried).
The first argument should be applied to elements of the second argument in order
until the first time it returns SOME v for some v and then v is the result of the call to first_answer.
If the first argument returns NONE for all list elements, then first_answer should raise the exception
NoAnswer. Hints: Sample solution is 5 lines and does nothing fancy. *)
fun first_answer f xs =
    case xs of
	[]    => raise NoAnswer
      | x::xs =>
	case f x of
	    NONE       => first_answer f xs
	  | SOME value => value;

(* Write a function all_answers of type (’a -> ’b list option) -> ’a list -> ’b list option
(notice the 2 arguments are curried). The first argument should be applied to elements of the second
argument. If it returns NONE for any element, then the result for all_answers is NONE. Else the
calls to the first argument will have produced SOME lst1, SOME lst2, ... SOME lstn and the result of
all_answers is SOME lst where lst is lst1, lst2, ..., lstn appended together (order doesn’t matter).
Hints: The sample solution is 8 lines. It uses a helper function with an accumulator and uses @. Note
all_answers f [] should evaluate to SOME [].  *)
fun all_answers f xs =
    let fun all_answers_helper xs acc =
	    case xs of
		[]    => SOME acc
	      | x::xs => case f x of
			     NONE => NONE
			   | SOME xs' => all_answers_helper xs (acc @ xs') 
    in
	all_answers_helper xs []
    end;

(* (This problem uses the pattern datatype but is not really about pattern-matching.) A function g has
been provided to you.
(a) In an ML comment, describe in a few English sentences the arguments that g takes and what g
computes (not how g computes it, though you will have to understand that to determine what g
computes). Note you write no code for this subproblem.
(b) Use g to define a function count_wildcards that takes a pattern and returns how many WildcardP
patterns it contains.
(c) Use g to define a function count_wild_and_variable_lengths that takes a pattern and returns
the number of Wildcard patterns it contains plus the sum of the string lengths of all the variables
in the variable patterns it contains. (Use String.size. We care only about variable names; the
constructor names are not relevant.)
(d) Use g to define a function count_a_var that takes a string and a pattern (as a pair) and returns
the number of times the string appears as a variable in the pattern. We care only about variable
names; the constructor names are not relevant. *)
(* b *) val count_wildcards = g (fn _ => 1) (fn _ => 0);
(* c *) val count_wild_and_variable_lengths = g (fn _ => 1) (fn string => String.size(string));
(* d *) fun count_a_var (string, p) = g (fn _ => 0) (fn s => case String.compare(string, s) of EQUAL => 1 | _ => 0) p;
    
(* Write a function check_pat that takes a pattern and returns true if and only if all the variables
appearing in the pattern are distinct from each other (i.e., use different strings). The constructor
names are not relevant. Hints: The sample solution uses two helper functions. The first takes a
pattern and returns a list of all the strings it uses for variables. Using foldl with a function that uses
@ is useful in one case. The second takes a list of strings and decides if it has repeats. List.exists may
be useful. Sample solution is 15 lines. These are hints: We are not requiring foldl and List.exists
here, but they make it easier. *)			
fun check_pat p =
    let
	fun collect_variables (p, acc) =
	    case p of
		VariableP name          => name::acc
	      | ConstructorP(string, p) => collect_variables(p, acc)
  	      | TupleP ps               => (List.foldl (fn (p, acc') => collect_variables(p, acc')) [] ps) @ acc
	      | _                       => acc;
	fun repeats (names, acc) =
	    case names of
		[]       => acc
	      | n::names => repeats(names, (List.exists (fn s => s = n) names) orelse acc)
    in
	not (repeats((collect_variables (p, [])), false))
    end;

(* Write a function match that takes a valu * pattern and returns a (string * valu) list option,
namely NONE if the pattern does not match and SOME lst where lst is the list of bindings if it does.
Note that if the value matches but the pattern has no patterns of the form VariableP s, then the
result is SOME []. Hints: Sample solution has one case expression with 7 branches. The branch for
tuples uses all_answers and ListPair.zip. Sample solution is 13 lines. Remember to look above for
the rules for what patterns match what values, and what bindings they produce. These are hints: We
are not requiring all_answers and ListPair.zip here, but they make it easier. *)
fun match v p =
    case p of
	(* matches any value but produces no binding *)
	WildcardP           => SOME []
      (* matches any value and produces simple binding *)
      | VariableP s         => SOME [(s, v)]
      (* matches Unit value only and produces no binding *)
      | UnitP               => (case v of
				    Unit => SOME []
				  | _    => NONE)
      (* matches Constant if valu = pattern value and produces no binding *)
      | ConstantP i         => (case v of
				    Constant j => if i = j then SOME [] else NONE
				  | _          => NONE) 
      (* matches Constructor if s = s' and if p matches v *)
      | ConstructorP (s, p) => (case v of
				    Constructor (s', v) => if s = s' then (match v p) else NONE
				  | _                   => NONE)
      (* matches Tuple if ps and vs have same length and each pi match vi *)
      | TupleP ps           => (case v of
				    Tuple vs => (all_answers (fn (v, p) => (match v p)) (ListPair.zipEq(vs, ps)) handle UnequalLengths => NONE)
				  | _        => NONE);

(* Write a function first_match that takes a value and a list of patterns and returns a
(string * valu) list option, namely NONE if no pattern in the list matches or SOME lst where
lst is the list of bindings for the first pattern in the list that matches. Use first_answer and a
handle-expression. Hints: Sample solution is 3 lines. *)
fun first_match v ps =
    (SOME (first_answer (fn p => match v p) ps))
    handle NoAnswer => NONE;

(* Write a function typecheck_patterns that “type-checks” a pattern list. Types
for our made-up pattern language are defined by:
datatype typ = AnythingT (* any type of value is okay *)
| UnitT (* type for Unit *)
| IntT (* type for integers *)
| TupleT of typ list (* tuple types *)
| DatatypeT of string (* some named datatype *)
typecheck_patterns should have type ((string * string * typ) list) * (pattern list) -> typ option.
The first argument contains elements that look like ("foo","bar",IntT), which means constructor foo
makes a value of type Datatype "bar" given a value of type IntT. Assume list elements all have different
first fields (the constructor name), but there are probably elements with the same second field (the datatype
name). Under the assumptions this list provides, you “type-check” the pattern list to see if there exists
some typ (call it t) that all the patterns in the list can have. If so, return SOME t, else return NONE.
You must return the “most lenient” type that all the patterns can have. For example, given patterns
TupleP [VariableP "x", VariableP "y"] and TupleP [WildcardP, WildcardP], return
SOME (TupleT [AnythingT, AnythingT]) even though they could both have type TupleT [IntT, IntT].
As another example, if the only patterns are TupleP [WildcardP, WildcardP] and
TupleP [WildcardP, TupleP [WildcardP, WildcardP]], you must return
SOME (TupleT [AnythingT, TupleT[AnythingT, AnythingT]]). *)
fun typecheck_patterns cs ps =
    let
	(* Typecheck 1 pattern  *)
	fun typecheck_pattern cs p =
	    case p of
		WildcardP           => SOME AnythingT
	      | VariableP x         => SOME AnythingT
	      | UnitP               => SOME UnitT
	      | ConstantP i         => SOME IntT
	      | ConstructorP (c, p) => (
		  let
		      fun find_c cs =
			  case cs of
			      [] => NONE
			    | (c', dt, t)::cs => (if c = c'
						  then (
						      case (typecheck_pattern cs p) of
							 SOME t_p => (
							  if t_p = t
							  then SOME (DatatypeT dt)
							  else NONE)
						       | NONE => NONE 
						  )
						  else find_c cs)
		  in
		      find_c cs
		  end)
	      | TupleP ps => (
		  let
		      fun type_list cs ps =
			  case ps of
			      []    => SOME []
			    | p::ps => (case (typecheck_pattern cs p) of
					    SOME t => (case (type_list cs ps) of
							   SOME ts => SOME (t::ts)
							 | NONE    => NONE)
					  | NONE => NONE)
		  in
		      case (type_list cs ps) of
			  SOME ts => SOME (TupleT ts)
			| NONE => NONE 
		  end);
	(* TODO *)
	(* Find most lenient common type  *)
	fun most_lenient_common_type ts =
	    let
		fun all_equal t =
		    List.all (fn t' => t = t')
		fun find_common types =
		    case types of
			[]    => NONE
		      | t::ts => (
			  if (all_equal t types)
			  then SOME t
			  else SOME AnythingT)
	    in
		find_common ts
	    end
	(* Extract all types  *)	
	val types = List.map (typecheck_pattern cs) ps
    in
	if (List.exists (fn t => case t of NONE => true 
					 | _    => false ) types)
	then NONE
	else case types of
		 []    => NONE 
	       | types => most_lenient_common_type types 
    end;
	
