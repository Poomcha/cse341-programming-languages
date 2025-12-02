(* CSE 341, HW2 Provided Code *)

(* main datatype definition we will use throughout the assignment *)
datatype json =
         Num of real (* real is what SML calls floating point numbers *)
       | String of string
       | False
       | True
       | Null
       | Array of json list
       | Object of (string * json) list

(* some examples of values of type json *)
val json_pi    = Num 3.14159
val json_hello = String "hello"
val json_false = False
val json_array = Array [Num 1.0, String "world", Null]
val json_obj   = Object [("foo", json_pi), ("bar", json_array), ("ok", True)]

(* some provided one-liners that use the standard library and/or some features
   we have not learned yet. (Only) the challenge problem will need more
   standard-library functions. *)

(* dedup : string list -> string list -- it removes duplicates *)
fun dedup xs = ListMergeSort.uniqueSort String.compare xs

(* strcmp : string * string -> order compares strings alphabetically
   where datatype order = LESS | EQUAL | GREATER *)
val strcmp = String.compare                                        
                        
(* convert an int to a real *)
val int_to_real = Real.fromInt

(* absolute value of a real *)
val real_abs = Real.abs

(* convert a real to a string *)
val real_to_string = Real.toString

(* return true if a real is negative : real -> bool *)
val real_is_negative = Real.signBit

(* We now load 3 files with police data represented as values of type json.
   Each file binds one variable: small_incident_reports (10 reports), 
   medium_incident_reports (100 reports), and large_incident_reports 
   (1000 reports) respectively.

   However, the large file is commented out for now because it will take 
   about 15 seconds to load, which is too long while you are debugging
   earlier problems.  In string format, we have ~10000 records -- if you
   do the challenge problem, you will be able to read in all 10000 quickly --
   it's the "trick" of giving you large SML values that is slow.
*)

(* Make SML print a little less while we load a bunch of data. *)
       ; (* this semicolon is important -- it ends the previous binding *)
Control.Print.printDepth := 3;
Control.Print.printLength := 3;

use "parsed_small_police.sml";
use "parsed_medium_police.sml";

(* uncomment when you are ready to do the problems needing the large report*)
use "parsed_large_police.sml"; 

val large_incident_reports_list =
    case large_incident_reports of
        Array js => js
      | _ => raise (Fail "expected large_incident_reports to be an array")


(* Now make SML print more again so that we can see what we're working with. *)
; Control.Print.printDepth := 20;
Control.Print.printLength := 20;

(**** PUT PROBLEMS 1-8 HERE ****)

(* make_silly_json : int -> json *)
(* takes an int i and returns a json. The result should represent
a JSON array of JSON objects where every object in the array has two fields, "n" and "b". Every
object’s "b" field should hold true (i.e., True). The first object in the array should have a "n" field
holding the JSON number i.0, the next object should have an "n" field holding ((i − 1).0 and so on
where the last object in the array has an "n" field holding 1.0. If i is 0, produce an array with 0
objects; assume i is not negative. *)
fun make_silly_json (i) =
    case i of
	0 => Array([])
      | i'  =>
	let
	    fun silly_json (i'') =
		Object([("n", Num(Real.fromInt(i''))), ("b", True)]);
	    fun helper (i', acc) =
		if (i' = i)
		then silly_json(i)::acc
		else  helper(i'+1, silly_json(i')::acc)
	in
	    Array(helper(1, []))
	end

(* assoc : ''a * (''a * 'b) list -> 'b option *)
(* takes two arguments k
and xs. It should return SOME v1 if (k1,v1) is the pair in the list closest to the beginning of the list
for which k and k1 are equal. If there is no such pair, assoc returns NONE. *)
fun assoc (k, xs) =
    case xs of
	[] => NONE
     |  (u, v)::xs' => if k = u then SOME v else assoc(k, xs')

(* dot : json * string -> json option *)
(* takes a json (call it j) and a string (call it f) and returns a json option.
If j is an object that has a field named f, then return SOME v where v is the contents of that field. If
j is not an object or does not contain a field f, then return NONE. *)
fun dot (j, f) =
    case j of
	Object(xs) => assoc(f, xs)
      | _ => NONE

(* one_fields : json -> string list *)
(* takes a json and returns a string list. If the argument is an
object, then return a list holding all of its field names (not field contents). Else return the empty list.
Use a tail-recursive, locally defined helper function. It is easiest to have the result have the strings in
reverse order from how they appear in the object and this reverse order is fine/expected. *)
fun one_fields (j) =
    case j of
	Object(xs) => let fun extract_fields_names (l, acc) =
			      case l of
				  [] => acc
				| (n, v)::xs' => extract_fields_names(xs', n::acc)
		      in
			  extract_fields_names(xs, [])
		      end
     | _ => [] 

(* no_repeats : string list -> bool *)
(* Takes a string list and returns a bool that is true if and only
if no string appears more than once in the input. Do not (!) use any explicit recursion. Rather, use
helper functions length (pre-defined in SML) and dedup (provided earlier in the file). *)
fun no_repeats (l) =
    List.length(dedup(l)) = List.length(l)

(* recursive_no_field_repeats : json -> bool *)
(* takes a json and returns a bool that is true
if and only if no object anywhere “inside” (arbitrarily nested) the json argument has repeated field
names. (Notice the proper answer for a json value like False is true. Also note that it is not relevant
that different objects may have field names in common.) In addition to using some of your previous
functions, you will want two locally defined helper functions for processing the elements of a JSON
array and the contents of a JSON object’s fields. By defining these helper functions locally, they can
call recursive_no_field_repeats in addition to calling themselves recursively. *)
fun recursive_no_field_repeats (j) =
    let
	fun helper_object (l, acc) =
	    case l of
		(n, j)::ls => helper_object(ls, acc andalso recursive_no_field_repeats(j)) 
	      | []         => acc
	fun helper_array (l, acc) =
	    case l of
		Object(ls)::ls' => helper_array(ls', acc andalso recursive_no_field_repeats(Object(ls)))
		| [] => acc 
    in
	    case j of
		Object(xs) => helper_object(xs, no_repeats(one_fields(j)))
	      | Array(xs)  => helper_array(xs, true)
	      | _          => true
    end
	
(* count_occurences : string list * exn -> (string * int) list *)
(* If the string list argument is sorted (in terms of the ordering implied by the strcmp function we provided
you), then the function should return a list where each string is paired with the number of times it
occurs. (The order in the output list does not matter.) If the list is not sorted, then raise the exn
argument. Your implementation should make a single pass over the string list argument, primarily
using a tail-recursive helper function. You will want the helper function to take a few arguments,
including the “current” string and its “current” count. *)
fun count_occurrences (l, e) =
    let fun helper (l, acc, res) =
	    case l of
		(* TODO  *)
		[] => res
	      | s::[] => 
		  (case acc of
		      ("", 0) => (s, 1)::res
		    | (s', i) => if s = s' then (s', i + 1)::res else (s, 1)::acc::res)
	      | s::ss =>
		(case acc of
		     ("", 0) => helper(ss, (s, 1), res)
		   | (s', i) =>
		     (case strcmp(s', s) of
			  GREATER => raise e
			| EQUAL   => helper(ss, (s', i + 1), res)
			| LESS    => helper(ss, (s, 1), acc::res)))
    in
	helper(l, ("", 0), [])
    end

(* string_values_for_field : string * (json list) -> string list *)
(*For any object in the json list
that has a field equal to the string and has contents that are a JSON string (e.g., String "hi") put
the contents string (e.g., "hi") in the output list (order does not matter; the output should have
duplicates when appropriate). Assume no single object has repeated field names. *)
fun string_values_for_field (s, js) =
    (* helper : json list  * string list -> string list *)
    let fun helper (js, acc) =
	    case js of
		j::js' => (case j of
			       Object(xs) => helper(js', (case dot(j, s) of
							      NONE  => acc
							    | SOME v => (case v of
									     String t => t::acc
									  | _ => acc )))
			     | _ => helper(js', acc))
	      | []       => acc 
    in
	helper(js, [])
    end
	
(* histogram and histogram_for_field are provided, but they use your 
   count_occurrences and string_values_for_field, so uncomment them 
   after doing earlier problems *)

(* histogram_for_field takes a field name f and a list of objects js and 
   returns counts for how often a string is the contents of f in js. *)
	
exception SortIsBroken

fun histogram (xs : string list) : (string * int) list =
  let
    fun compare_strings (s1 : string, s2 : string) : bool = s1 > s2

    val sorted_xs = ListMergeSort.sort compare_strings xs
    val counts = count_occurrences (sorted_xs,SortIsBroken)

    fun compare_counts ((s1 : string, n1 : int), (s2 : string, n2 : int)) : bool =
      n1 < n2 orelse (n1 = n2 andalso s1 < s2)
  in
    ListMergeSort.sort compare_counts counts
  end

fun histogram_for_field (f,js) =
  histogram (string_values_for_field (f, js))


(**** PUT PROBLEMS 9-11 HERE ****)
(* filter_field_value : string * string * json list -> json list *)	
(* The output should be a subset of the third argument, containing exactly those elements of the input list
that have a field with name equal to the first string argument and that field’s contents are a JSON
string equal to the second string argument. *)
fun filter_field_value (s1, s2, js) =
    let fun helper (js, acc) =
	    case js of
		j::js' => (case j of
			       Object(xs) => helper(js', (case dot(j, s1) of
							      NONE => acc
							    | SOME v => (case v of
									     String t => if t = s2 then j::acc else acc
									   | _ => acc)))
			     | _ => helper(js', acc))
	      | [] => acc 
    in
	helper(js, [])
    end	    

val large_event_clearance_description_histogram = histogram_for_field("event_clearance_description", large_incident_reports_list)

val large_hundred_block_location_histogram = histogram_for_field("hundred_block_location", large_incident_reports_list)

;Control.Print.printDepth := 3;
Control.Print.printLength := 3;

(**** PUT PROBLEMS 12-15 HERE ****)

val forty_third_and_the_ave_reports = filter_field_value("hundred_block_location", "43XX BLOCK OF UNIVERSITY WAY NE", large_incident_reports_list)

val forty_third_and_the_ave_event_clearance_description_histogram = histogram_for_field("event_clearance_desrciption", forty_third_and_the_ave_reports)

val nineteenth_and_forty_fifth_reports = filter_field_value("hundred_block_location", "45XX BLOCK OF 19TH AVE NE", large_incident_reports_list)

val nineteenth_and_forty_fifth_event_clearance_description_histogram = histogram_for_field("event_clearance_desrciption", nineteenth_and_forty_fifth_reports)						   


;Control.Print.printDepth := 20;
Control.Print.printLength := 20;

(**** PUT PROBLEMS 16-19 HERE ****)

(* concat_with : string * string list -> string  *)
(* Returns all the strings in the list concatenated together, separated by the separator. The
separator should be only between elements, not at the beginning or end. Use ML’s ^ operator for
concatenation (e.g., "hello" ^ "world" evaluates to "helloworld"). *)
fun concat_with (s, ss) =
    let fun helper (ss, acc) =
	    case ss of
		[]      => acc
	      | s'::[] => acc^s'
	      | s'::ss' => helper(ss', acc^s'^s)   
    in
	helper(ss, "")
    end

(* quote_string : string -> string *)	
(* takes a string and returns a string that is the same except
there is an additional " character at the beginning and end. *)	
fun quote_string (s) =
    "\""^s^"\""

(* real_to_string_for_json : real -> string *)
(* takes a real and returns a string. You can’t quite
just use the real_to_string function we provided because in ML negative numbers start with ~, but
we want the more common - character. But we also provided real_abs. *)
fun real_to_string_for_json (r) =
    if real_is_negative(r) then "-"^real_to_string(real_abs(r)) else real_to_string(r)

(* json_to_string : json -> string *)										   
(* converts a json into the proper string encoding in terms of the
syntax described on the first page of this assignment. The three previous problems are all helpful, but
you will also want local helper functions for processing arrays and objects (hint: in both cases, create
a string list that you then pass to concat_with). *)
fun json_to_string (j) =
    let fun helper_object (xs, acc) =
	    case xs of
		[]          => "{"^concat_with(", ", acc)^"}"
	      | (f, v)::xs' => helper_object(xs', acc@[(quote_string(f)^" : "^json_to_string(v))])
	fun helper_array(js, acc) =
	    case js of
		[] => "["^concat_with(", ", acc)^"]"
	      | j::js' => helper_array(js', acc@[json_to_string(j)]) 				     
	fun helper (j, acc) =
	    case j of
		Num(r) => acc^real_to_string_for_json(r)
	      | String(s) => acc^quote_string(s)
	      | False  => acc^"false"
	      | True => acc^"true"
	      | Null => acc^"null"
	      | Array(js) => helper_array(js, [])
	      | Object(xs) => helper_object(xs, [])
    in
	helper(j, "")
    end
    
(* For CHALLENGE PROBLEMS, see hw2.challenge.sml *)

