use "hw1.sml";

fun test_is_leap_year () =
    let
	val test_1 = is_leap_year(2000) (* true *)
	val test_2 = is_leap_year(1999) (* false *)
	val test_3 = is_leap_year(1900) (* false *)
	val test_4 = is_leap_year(2004) (* true *)
    in
	test_1 andalso not test_2 andalso not test_3 andalso test_4
    end

val res_test_is_leap_year = test_is_leap_year()

fun test_get_days_in_month () =
    let
	val test_1 = get_days_in_month(2, 1999) (* 28 *)
	val test_2 = get_days_in_month(2, 2000) (* 29 *)
	val test_3 = get_days_in_month(4, 2000) (* 30 *)
	(* val test_4 = get_days_in_month(13, 1999) (* ERROR *) *)
    in
	test_1 = 28 andalso test_2 = 29 andalso test_3 = 30
    end

val res_test_get_days_in_month = test_get_days_in_month()

fun test_is_valid_month () =
    let
	val test_1 = is_valid_month(1) (* true *)
	val test_2 = is_valid_month(0) (* false *)
	val test_3 = is_valid_month(13) (* false *)
	val test_4 = is_valid_month(11) (* true *)
	val test_5 = is_valid_month(12) (* true *)
    in
	test_1 andalso not test_2 andalso not test_3 andalso test_4 andalso test_5
    end

val res_test_is_valid_month = test_is_valid_month()

fun test_is_valid_date () =
    let
	val test_1 = is_valid_date((1, 2, ~1)) (* false *)
	val test_2 = is_valid_date((1, 0, 10)) (* false *)
	val test_3 = is_valid_date((1, 13, 1)) (* false *)
	val test_4 = is_valid_date((0, 1, 1)) (* false *)
	val test_5 = is_valid_date((29, 2, 1999)) (* false *)
	val test_6 = is_valid_date((29, 2, 2000)) (* true *)
    in
	not (test_1 andalso test_2 andalso test_3 andalso test_4 andalso test_5) andalso test_6
    end

val res_test_is_valid_date = test_is_valid_date()

fun test_date_to_day_of_year () =
    let
	val test_1 = date_to_day_of_year((2, 2, 2000)) (* 33 *)
	val test_2 = date_to_day_of_year((1, 3, 2000)) (* 61 *)
	val test_3 = date_to_day_of_year((1, 3, 1999)) (* 60 *)	
    in
	test_1 = 33 andalso test_2 = 61 andalso test_3 = 60
    end

val res_test_date_to_day_of_year = test_date_to_day_of_year()

fun test_remove_duplicates () =
    let
	val test_1 = remove_duplicates([] : int list) (* [] *)
	val test_2 = remove_duplicates([1]) (* 1 *)
	val test_3 = remove_duplicates([1, 2, 3]) (* [1, 2, 3] *)
	val test_4 = remove_duplicates([1, 2, 2, 3 , 4, 5, 5, 5, 6]) (* [1, 2, 3, 4, 5, 6]  *)		      
    in
	test_1 = ([] : int list) andalso test_2 = [1] andalso test_3 = [1, 2, 3] andalso test_4 = [1, 2, 3, 4, 5, 6]
    end
		
val res_test_remove_duplicates = test_remove_duplicates()

fun test_is_older () =
    let	
	val test_1 = is_older((1, 10, 2001), (3, 2, 1995)) (* true *)
	val test_2 = is_older((10, 12, 2004), (10, 12, 2005)) (* false *)
	val test_3 = is_older((9, 8, 2022), (5, 7, 2022)) (* true *)
	val test_4 = is_older((9, 8, 2022), (7, 8, 2022)) (* true *)
    in
	test_1 andalso not test_2 andalso test_3 andalso test_4
    end
	
val res_test_is_older = test_is_older()

fun test_number_in_month () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = valOf (number_in_month(dates1, 1)) (* 2 *)
	val test_2 = valOf (number_in_month(dates1, 7)) (* 1 *)
	val test_3 = valOf (number_in_month(dates1, 3)) (* 0 *)
	(* val test_4 = number_in_month(dates1, 14) (* ERROR *)*)
	val test_5 = valOf (number_in_month(dates2, 8)) (* 0 *)			    
    in
	test_1 = 2 andalso test_2 = 1 andalso test_3 = 0 andalso test_5 = 0
    end

val res_test_number_in_month = test_number_in_month()

fun test_number_in_months () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = number_in_months(dates1, [3, 4]) (* 0 *)
	val test_2 = number_in_months(dates1, [1, 3, 8]) (* 2 *)
	val test_3 = number_in_months(dates1, [1, 2, 5, 7, 9]) (* 3 *)
	val test_4 = number_in_months(dates2, [1, 2, 4]) (* 0 *)
	val test_5 = number_in_months(dates1, []) (* 0 *)
    in
	test_1 = 0 andalso test_2 = 2 andalso test_3 = 3 andalso test_4 = 0 andalso test_5 = 0
    end

val res_test_number_in_months = test_number_in_months()

fun test_dates_in_month () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = dates_in_month(dates1, 2) (* [] *)
	val test_2 = dates_in_month(dates1, 1) (* [(1, 1, 2), (1, 1, 6)] *)
	val test_3 = dates_in_month(dates2, 3) (* [] *)
    in
	test_1 = [] andalso test_2 = [(1, 1, 2), (1, 1, 6)] andalso test_3 = []
    end

val res_test_dates_in_month = test_dates_in_month()

fun test_dates_in_months () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = dates_in_months(dates1, [3, 4]) (* [] *)
	val test_2 = dates_in_months(dates1, [1, 3, 8]) (* [(1, 1, 2), (1, 1, 6)] *)
	val test_3 = dates_in_months(dates1, [1, 2, 5, 7, 9]) (* [(1, 1, 2), (1, 1, 6)], (1, 7, 8) *)
	val test_4 = dates_in_months(dates2, [1, 2, 4]) (* [] *)
	val test_5 = dates_in_months(dates1, []) (* [] *)	
    in
	test_1 = [] andalso test_2 =  [(1, 1, 2), (1, 1, 6)] andalso test_3 =  [(1, 1, 2), (1, 1, 6), (1, 7, 8)] andalso test_4 = [] andalso test_5 = []
    end

val res_test_dates_in_months = test_dates_in_months()

fun test_get_nth () =
    let
	val abc = ["a", "b", "c"]
	val test_1 = get_nth([], 1) (* NONE *)
	val test_2 = get_nth(abc, 1) (* a *)
	val test_3 = get_nth(abc, 3) (* c *)
	val test_4 = get_nth(abc, 0) (* NONE *)
	val test_5 = get_nth(abc, 5) (* NONE *)
    in
	test_1 = NONE andalso valOf(test_2) = "a" andalso valOf(test_3) = "c" andalso test_4 = NONE andalso test_5 = NONE
    end

val res_test_get_nth = test_get_nth()

fun test_date_to_string () =
    let
	val test_1 = date_to_string((10, 9, 2015)) (* September-10-2015 *)
    in
	test_1 = "September-10-2015"
    end

val res_test_date_to_string = test_date_to_string()

fun test_number_before_reaching_sum () =
    let
	val test_1 = number_before_reaching_sum(1, [1, 3, 6]) (* 0 *)
	val test_2 = number_before_reaching_sum(5, [1, 3, 6]) (* 2 *)
    in
	test_1 = 0 andalso test_2 = 2
    end

val res_test_number_before_reaching_sum = test_number_before_reaching_sum()

fun test_what_month () =
    let
	val test_1 = what_month(1) (* 1 *)
	val test_2 = what_month(365) (* 12 *)
	val test_3 = what_month(65) (* 3 *)
    in
	test_1 = 1 (* andalso test_2 = 12 andalso test_3 = 3 *)
    end

val res_test_what_month = test_what_month()

fun test_month_range () =
    let
	val test_1 = month_range(1, 365) (* [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12] *)
	val test_2 = month_range(2, 1) (* [] *)
	val test_3 = month_range(82, 150) (* [3, 4, 5, 6] *)				
    in
	test_1 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12] andalso test_2 = [] andalso test_3 = [3, 4, 5]
    end

val res_test_month_range = test_month_range()

fun test_oldest () =
    let
	val test_1 = oldest([]) (* NONE *)
	val test_2 = oldest([(1, 1, 1), (1, 2, 3), (1, 4, 8)]) (* (1, 4, 8) *)
	val test_3 = oldest([(1, 1, 1), (1, 4, 8), (1, 2, 3)]) (* (1, 4, 8) *)
	val test_4 = oldest([(1, 4, 8), (1, 1, 1), (1, 2, 3)]) (* (1, 4, 8) *)		   
    in
	test_1 = NONE andalso valOf test_2 = (1, 4, 8) andalso valOf test_3 = (1, 4, 8) andalso valOf test_4 = (1, 4, 8)
    end

val res_test_oldest = test_oldest()

fun test_cumulative_sum () =
    let
	val test_1 = cumulative_sum([]) (* [] *)
	val test_2 = cumulative_sum([12]) (* [12] *)
	val test_3 = cumulative_sum([12, 27, 13]) (* [12, 39, 52] *)
	val test_4 = cumulative_sum([12, 27, 13, 10]) (* [12, 39, 52, 60] *)
    in
	test_1 = [] andalso test_2 = [12] andalso test_3 = [12, 39, 52] andalso test_4 = [12, 39, 52, 62]
    end

val res_test_cumulative_sum = test_cumulative_sum()

fun test_number_in_months_challenge () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = number_in_months_challenge(dates1, [3, 4, 4]) (* 0 *)
	val test_2 = number_in_months_challenge(dates1, [1, 3, 3, 8]) (* 2 *)
	val test_3 = number_in_months_challenge(dates1, [1, 2, 5, 7, 7, 9]) (* 3 *)
	val test_4 = number_in_months_challenge(dates2, [1, 2, 4, 4]) (* 0 *)
	val test_5 = number_in_months_challenge(dates1, []) (* 0 *)
    in
	test_1 = 0 andalso test_2 = 2 andalso test_3 = 3 andalso test_4 = 0 andalso test_5 = 0
    end
	
val res_test_number_in_months = test_number_in_months_challenge()

fun test_dates_in_months_challenge () =
    let
	val dates1 = [(1, 1, 2), (1, 7, 8), (1, 1, 6)]
	val dates2 = []
	val test_1 = dates_in_months_challenge(dates1, [3, 4]) (* [] *)
	val test_2 = dates_in_months_challenge(dates1, [1, 3, 3, 1, 8]) (* [(1, 1, 2), (1, 1, 6)] *)
	val test_3 = dates_in_months_challenge(dates1, [1, 1, 2, 5, 7, 9, 9]) (* [(1, 1, 2), (1, 1, 6)], (1, 7, 8) *)
	val test_4 = dates_in_months_challenge(dates2, [1, 2, 2, 4]) (* [] *)
	val test_5 = dates_in_months_challenge(dates1, []) (* [] *)	
    in
	test_1 = [] andalso test_2 =  [(1, 1, 2), (1, 1, 6)] andalso test_3 =  [(1, 1, 2), (1, 1, 6), (1, 7, 8)] andalso test_4 = [] andalso test_5 = []
    end
	
val res_test_dates_in_months = test_dates_in_months_challenge()						     
