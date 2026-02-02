use "exam.sml";

(* Problem 1 *)      
val test_problem_1 =
    let
	val tree9 = N(I(1), N(N(I(2), S("Hello")), I(6)))
	val tree0 = S("Hello")
	val tree1 = I(1)
		     
	val treeHi = N(I 3, S "hi")
		      
	val treeHo = N(S "3", S "ho")
		      
	val test_sum =
	    (sum tree9) = 9 andalso (sum tree0) = 0 andalso (sum tree1) = 1

	val test_stringify =
	    (stringify treeHi) = N(S "3", S "hi")

	val test_intify =
	    (intify treeHi) = treeHi andalso (intify treeHo) = N(I 3, S "ho")
    in
	test_sum andalso test_stringify andalso test_intify
    end;
	
(* Problem 2 *)
val test_problem_2 =
    let
	val testa = has_exactly_two_ints ta
	val testb = has_exactly_two_ints tb
	val testc = not (has_exactly_two_ints tc)
	val testd = not (has_exactly_two_ints td)
    in
	testa andalso testb andalso testc andalso testd
    end
