use "hw3.sml";

(* only_lowercase *)
val test_only_lowercase =
    let
	val test_1 = only_lowercase [] = []
	val test_2 = only_lowercase ["Operation", "Ult"] = []
	val test_3 = only_lowercase ["Hello", "hi"] = ["hi"]
    in
	test_1 andalso test_2 andalso test_3
    end
	;;
			       
(* longest_string1 *)
val test_longest_string1 =
    let
	val test_1 = longest_string1 [] = ""
	val test_2 = longest_string1 ["second"] = "second"
	val test_3 = longest_string1 ["first", "second", "third"] = "second"
	val test_4 = longest_string1 ["first", "second_1", "second_2", "third"] = "second_1"
    in
	test_1 andalso test_2 andalso test_3 andalso test_4
    end
	;;

(* longest_string2  *)
val test_longest_string2 =
    let
	val test = longest_string2 ["first", "second_1", "second_2", "third"] = "second_2"
    in
	test
    end
	;;

(* longest_string3 *)
val test_longest_string3 =
    let
	val test_1 = longest_string3 [] = ""
	val test_2 = longest_string3 ["second"] = "second"
	val test_3 = longest_string3 ["first", "second", "third"] = "second"
	val test_4 = longest_string3 ["first", "second_1", "second_2", "third"] = "second_1"
    in
	test_1 andalso test_2 andalso test_3 andalso test_4
    end
	;;

(* longest_string4  *)
val test_longest_string4 =
    let
	val test = longest_string4 ["first", "second_1", "second_2", "third"] = "second_2"
    in
	test
    end
	;;

(* longest_lowercase *)
val test_longest_lowercase =
    let
	val test_1 = longest_lowercase [] = ""
	val test_2 = longest_lowercase ["first", "Second", "Third"] = "first"
	val test_3 = longest_lowercase ["first", "second", "third", "Fourth"] = "second"
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* caps_no_X_string  *)
val test_caps_no_X_string =
    let
	val test_1 = caps_no_X_string "" = "" 
	val test_2 = caps_no_X_string "heLlO" = "HELLO"
	val test_3 = caps_no_X_string "AxXxxbBXxbXbAaXX" = "ABBBBAA"
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* first_answer *)
val test_first_answer =
    let
	val test_1 = (first_answer (fn x => if x <= 7 then SOME x else NONE) []) handle NoAnswer => ~1
	val test_2 = (first_answer (fn x => if x < 4 then SOME x else NONE) [6, 7, 2, 9]) = 2
	val test_3 = (first_answer (fn x => if x > 10 then SOME x else NONE) [11, 12, 8, 9]) = 11
	val test_4 = (first_answer (fn x => if x <= 7 then SOME x else NONE) [8, 9, 10, 11])
		     handle NoAnswer => ~1 
    in
	test_1 = ~1 andalso test_2 andalso test_3 andalso test_4 = ~1
    end
	;;

(* all_answers *)
val test_all_answers =
    let
	val test_1 = all_answers (fn x => if x < 7 then NONE else SOME [x + 1]) [1, 8] = NONE
	val test_2 = all_answers (fn x => if x < 7 then NONE else SOME [x + 1]) [9, 8] = SOME [10, 9]
	val test_3 = all_answers (fn x => if x < 7 then NONE else SOME [x + 1]) [] = SOME []
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* count_wildcards *)
val test_count_wildcards =
    let
	val test_1 = count_wildcards WildcardP = 1
	val test_2 = count_wildcards (ConstantP(0)) = 0
	val test_3 = count_wildcards (TupleP [ConstantP(1), WildcardP, VariableP("Word"), ConstructorP("Wildcard", WildcardP), TupleP [UnitP, WildcardP]]) = 3
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* count_wild_and_variable_lengths *)
val test_count_wild_and_variable_lengths =
    let
	val test_1 = count_wild_and_variable_lengths WildcardP = 1
	val test_2 = count_wild_and_variable_lengths (ConstantP(0)) = 0
	val test_3 = count_wild_and_variable_lengths (TupleP [ConstantP(1), WildcardP, VariableP("Word"), ConstructorP("Wildcard", WildcardP), TupleP [UnitP, WildcardP, VariableP("Wildcard")]]) = (3 + 4 + 8)
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* count_a_var *)
val test_a_var =
    let
	val test_1 = count_a_var("Wildcard", WildcardP) = 0
	val test_2 = count_a_var("Wildcard", VariableP("Wildcard")) = 1
	val test_3 = count_a_var("Wildcard", (TupleP [ConstantP(1), WildcardP, VariableP("Word"), ConstructorP("Wildcard", VariableP("Wildcard")), TupleP [UnitP, WildcardP, VariableP("Wildcard")]])) = 2
    in
	test_1 andalso test_2 andalso test_3
    end
	;;

(* check_pat *)
val test_check_pat =
    let
	val test_1 = check_pat(TupleP [ConstantP(1), WildcardP, VariableP("Word"), ConstructorP("Wildcard", VariableP("Wildcard")), TupleP [UnitP, WildcardP, VariableP("Wildcard")]]) = false
	val test_2 = check_pat(VariableP("Wildcard")) = true
	val test_3 = check_pat(TupleP [ConstantP(1), WildcardP, VariableP("Word"), ConstructorP("Wildcard", VariableP("Wildcard")), TupleP [UnitP, WildcardP, VariableP("What")]]) = true
	val test_4 = check_pat(ConstantP(0)) = true
    in
	test_1 andalso test_2 andalso test_3 andalso test_4
    end
	;;

(* match *)
val test_match =
    let
        (* 1. WildcardP *)
        val test_wildcard_1 = match (Constant 42) (WildcardP) = SOME []
        val test_wildcard_2 = match (Unit) (WildcardP) = SOME []
        val test_wildcard_3 = match (Constructor("A", Constant 1)) (WildcardP) = SOME []
        val test_wildcard_4 = match (Tuple [Constant 1, Unit]) (WildcardP) = SOME []

        (* 2. VariableP *)
        val test_var_1 = match (Constant 42) (VariableP "x") = SOME [("x", Constant 42)]
        val test_var_2 = match (Unit) (VariableP "y") = SOME [("y", Unit)]
        val test_var_3 = match (Constructor("A", Constant 1)) (VariableP "z") = SOME [("z", Constructor("A", Constant 1))]
        (* 3. UnitP *)
        val test_unit_1 = match (Unit) (UnitP) = SOME []
        val test_unit_2 = match (Constant 1) (UnitP) = NONE

        (* 4. ConstantP *)
        val test_const_1 = match (Constant 5) (ConstantP 5) = SOME []
        val test_const_2 = match (Constant 5) (ConstantP 3) = NONE

        (* 5. ConstructorP *)
        val test_cons_1 = match (Constructor("A", Constant 1)) (ConstructorP("A", VariableP "x")) = SOME [("x", Constant 1)]
        val test_cons_2 = match (Constructor("A", Constant 1)) (ConstructorP("B", VariableP "x")) = NONE
        val test_cons_3 = match (Constructor("A", Constant 1)) (ConstructorP("A", ConstantP 1)) = SOME []
        val test_cons_4 = match (Constructor("A", Constant 1)) (ConstructorP("A", ConstantP 2)) = NONE

        (* 6. TupleP *)
        val test_tuple_1 = match (Tuple [Constant 1, Unit]) (TupleP [ConstantP 1, UnitP]) = SOME []
        val test_tuple_2 = match (Tuple [Constant 1, Unit]) (TupleP [VariableP "x", VariableP "y"]) = SOME [("x", Constant 1), ("y", Unit)]
        val test_tuple_3 = match (Tuple [Constant 1, Unit]) (TupleP [ConstantP 1, ConstantP 2]) = NONE
        val test_tuple_4 = match (Tuple [Constant 1, Unit]) (TupleP [ConstantP 1]) = NONE
        val test_tuple_5 = match (Tuple []) (TupleP []) = SOME []

        (* 7. Complex cases *)
        val test_complex_1 = match (Constructor("Cons", Tuple [Constant 1, Unit])) (ConstructorP("Cons", TupleP [VariableP "hd", VariableP "tl"])) = SOME [("hd", Constant 1), ("tl", Unit)]
        val test_complex_2 = match (Tuple [Constructor("A", Constant 1), Unit]) (TupleP [ConstructorP("A", VariableP "x"), UnitP]) = SOME [("x", Constant 1)]
        val test_complex_3 = match (Tuple [Constructor("A", Constant 1), Unit]) (TupleP [ConstructorP("B", VariableP "x"), UnitP]) = NONE

    in
        test_wildcard_1 andalso test_wildcard_2 andalso test_wildcard_3 andalso test_wildcard_4 andalso
        test_var_1 andalso test_var_2 andalso test_var_3 andalso
        test_unit_1 andalso test_unit_2 andalso
        test_const_1 andalso test_const_2 andalso
        test_cons_1 andalso test_cons_2 andalso test_cons_3 andalso test_cons_4 andalso
        test_tuple_1 andalso test_tuple_2 andalso test_tuple_3 andalso test_tuple_4 andalso test_tuple_5 andalso
        test_complex_1 andalso test_complex_2 andalso test_complex_3
    end
	;;

(* first-match *)
val test_first_match =
    let
        (* 1. 0 Match *)
        val test_none_1 = first_match (Constant 5) [] = NONE
        val test_none_2 = first_match (Constant 5) [ConstantP 3, ConstantP 4] = NONE
        val test_none_3 = first_match (Unit) [ConstantP 1, TupleP []] = NONE
											   
        (* 2. 1st Matches, without variable *)
        val test_first_no_bind_1 = first_match (Constant 5) [ConstantP 5, ConstantP 6] = SOME []
        val test_first_no_bind_2 = first_match (Unit) [UnitP, VariableP "x"] = SOME []
        val test_first_no_bind_3 = first_match (Tuple [Constant 1, Unit]) [TupleP [ConstantP 1, UnitP], WildcardP] = SOME []

        (* 3. 1st Matches, w/ variable *)
        val test_first_bind_1 = first_match (Constant 5) [VariableP "x", ConstantP 5] = SOME [("x", Constant 5)]
        val test_first_bind_2 = first_match (Tuple [Constant 1, Unit]) [TupleP [VariableP "a", VariableP "b"], WildcardP] = SOME [("a", Constant 1), ("b", Unit)]
        val test_first_bind_3 = first_match (Constructor("A", Constant 1)) [ConstructorP("A", VariableP "y"), WildcardP] = SOME [("y", Constant 1)]
																
        (* 4. Some pattern matches *)
        val test_first_only_1 = first_match (Constant 5) [ConstantP 3, VariableP "x", ConstantP 5] = SOME [("x", Constant 5)]
        val test_first_only_2 = first_match (Unit) [ConstantP 1, UnitP, VariableP "x"] = SOME []
        val test_first_only_3 = first_match (Tuple [Constant 1, Unit]) [TupleP [ConstantP 2], TupleP [VariableP "a", VariableP "b"], WildcardP] = SOME [("a", Constant 1), ("b", Unit)]
																		       
        (* 5. Complex cases *)
        val test_complex_1 = first_match (Constructor("Cons", Tuple [Constant 1, Unit])) [
		ConstructorP("Cons", TupleP [VariableP "hd", VariableP "tl"]),
            WildcardP,
            ConstructorP("Nil", UnitP)
            ] = SOME [("hd", Constant 1), ("tl", Unit)]
		 
        val test_complex_2 = first_match (Tuple [Constructor("A", Constant 1), Unit]) [
		TupleP [ConstructorP("B", VariableP "x"), UnitP],
            TupleP [ConstructorP("A", VariableP "y"), UnitP],
            WildcardP
            ] = SOME [("y", Constant 1)]
		 
        (* 6. Empty *)
        val test_empty = first_match (Constant 5) [] = NONE
							   
    in
        test_none_1 andalso test_none_2 andalso test_none_3 andalso
        test_first_no_bind_1 andalso test_first_no_bind_2 andalso test_first_no_bind_3 andalso
        test_first_bind_1 andalso test_first_bind_2 andalso test_first_bind_3 andalso
        test_first_only_1 andalso test_first_only_2 andalso test_first_only_3 andalso
        test_complex_1 andalso test_complex_2 andalso
        test_empty
    end
	;;

	(* typecheck_patterns *)
(* typecheck_patterns tests *)
val test_typecheck_patterns =
    let
        (* Helper function to create a simple constructor list *)
        val simple_constructors = [
            ("Cons", "List", TupleT [IntT, DatatypeT "List"]),
            ("Nil", "List", UnitT),
            ("Leaf", "Tree", IntT),
            ("Node", "Tree", TupleT [DatatypeT "Tree", DatatypeT "Tree"])
        ]
				      
        (* 1. WildcardP and VariableP: Always return AnythingT *)
        val test_wildcard = typecheck_patterns (simple_constructors, [WildcardP]) = SOME AnythingT
        val test_variable = typecheck_patterns (simple_constructors, [VariableP "x"]) = SOME AnythingT
											     
        (* 2. UnitP and ConstantP: Return UnitT and IntT respectively *)
        val test_unit = typecheck_patterns (simple_constructors, [UnitP]) = SOME UnitT
        val test_constant = typecheck_patterns (simple_constructors, [ConstantP 42]) = SOME IntT
											    
        (* 3. ConstructorP: Simple cases *)
        val test_cons = typecheck_patterns (simple_constructors, [ConstructorP ("Cons", TupleP [ConstantP 1, WildcardP])]) = SOME (DatatypeT "List")
        val test_nil = typecheck_patterns (simple_constructors, [ConstructorP ("Nil", UnitP)]) = SOME (DatatypeT "List")
        val test_leaf = typecheck_patterns (simple_constructors, [ConstructorP ("Leaf", ConstantP 5)]) = SOME (DatatypeT "Tree")
													      
        (* 4. ConstructorP: Invalid constructor *)
        val test_invalid_constructor = typecheck_patterns (simple_constructors, [ConstructorP ("Unknown", WildcardP)]) = NONE
															     
        (* 5. TupleP: Simple cases *)
        val test_tuple_simple = typecheck_patterns (simple_constructors, [TupleP [ConstantP 1, UnitP]]) = SOME (TupleT [IntT, UnitT])
        val test_tuple_wildcard = typecheck_patterns (simple_constructors, [TupleP [WildcardP, WildcardP]]) = SOME (TupleT [AnythingT, AnythingT])
														   
        (* 6. TupleP: Nested tuples *)
        val test_tuple_nested = typecheck_patterns (simple_constructors, [
						       TupleP [ConstantP 1, TupleP [WildcardP, UnitP]]
						   ]) = SOME (TupleT [IntT, TupleT [AnythingT, UnitT]])
		  
        (* 7. TupleP: Incompatible inner types *)
        val test_tuple_incompatible = typecheck_patterns (simple_constructors, [
							     TupleP [ConstantP 1, UnitP],
            TupleP [ConstantP 1, ConstantP 2]
							 ]) = NONE
		 
        (* 8. Multiple patterns: Same type *)
        val test_multiple_same = typecheck_patterns (simple_constructors, [
							TupleP [WildcardP, WildcardP],
            TupleP [VariableP "x", VariableP "y"]
						    ]) = SOME (TupleT [AnythingT, AnythingT])
		  
        (* 9. Multiple patterns: Different types *)
        val test_multiple_different = typecheck_patterns (simple_constructors, [
							     TupleP [ConstantP 1, UnitP],
            TupleP [WildcardP, ConstantP 2]
							 ]) = NONE
		 
        (* 10. Multiple patterns: Complex case with constructors and tuples *)
        val test_multiple_complex = typecheck_patterns (simple_constructors, [
							   ConstructorP ("Cons", TupleP [ConstantP 1, ConstructorP ("Nil", UnitP)]),
            ConstructorP ("Cons", TupleP [ConstantP 2, WildcardP])
						       ]) = SOME (DatatypeT "List")
		  
        (* 11. Empty pattern list *)
        val test_empty_patterns = typecheck_patterns (simple_constructors, []) = NONE
										     
        (* 12. ConstructorP: Complex nested case *)
        val test_nested_constructor = typecheck_patterns (simple_constructors, [
							     ConstructorP ("Node", TupleP [
			      ConstructorP ("Leaf", ConstantP 3),
                ConstructorP ("Leaf", ConstantP 4)
			 ])
							 ]) = SOME (DatatypeT "Tree")
    in
        test_wildcard andalso test_variable andalso
        test_unit andalso test_constant andalso
        test_cons andalso test_nil andalso test_leaf andalso
        test_invalid_constructor andalso
        test_tuple_simple andalso test_tuple_wildcard andalso
        test_tuple_nested andalso test_tuple_incompatible andalso
        test_multiple_same andalso test_multiple_different andalso
        test_multiple_complex andalso
        test_empty_patterns andalso
        test_nested_constructor
    end
	;;
