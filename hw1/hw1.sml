(* date : int * int * int *)
(*        day * mon * yea *)
(* year >= 0 / 1 <= month <= 12 / day <= 31 / 1 <= day_of_year <= 365 *)
	      
(* --- HELPERS --- *)
(* is_leap_year : year -> bool *)
fun is_leap_year (year: int) =
    year mod 400 = 0 orelse (not(year mod 100 = 0) andalso year mod 4 = 0)

(* get_days_in_month : date -> int *)
fun get_days_in_month (month : int, year : int) =
    let
	val days_in_months = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
	fun get_list_index (list : int  list, index : int) =
	    if list = [] orelse (null list)
	    then NONE
	    else if index = 1
	    then SOME (hd list)
	    else get_list_index(tl list, index - 1)
    in
	let val days = get_list_index(days_in_months, month)
	in
	    if is_leap_year(year) andalso month = 2 then valOf(days) + 1 else valOf days
	end
    end

(* is_valid_month : int -> bool *)
fun is_valid_month (month : int) =
    month >= 1 andalso month <= 12
	
(* is_valid_date : date -> bool *)
fun is_valid_date (date : (int * int * int)) =
    (#3 date) >= 0 andalso ((#2 date) >= 1 andalso (#2 date) <= 12) andalso ((#1 date) >= 1 andalso (#1 date) <= get_days_in_month((#2 date), (#3 date)))
	     
(* date_to_day_of_year : date -> int *)
fun date_to_day_of_year (date : (int * int * int)) =
    let
	fun sum_days (acc_days : int, acc_month: int) =
	    if acc_month = (#2 date)
	    then acc_days + (#1 date)
	    else acc_days + sum_days(get_days_in_month(acc_month, (#3 date)), acc_month + 1)
    in
	sum_days(0, 1)
    end

(* remove_duplicates : int list -> int list *)							   
fun remove_duplicates(list : int list) =
    let
	fun is_in(test : int, list : int list) =
	    if list = []
	    then false
	    else
		if (hd list) = test
		then true
		else is_in(test, (tl list))
	fun remove_duplicates_helper(l : int list, list_helper : int list) =
	    if l = []
	    then list_helper
	    else
		if is_in((hd l), list_helper)
		then remove_duplicates_helper((tl l), list_helper)
		else remove_duplicates_helper((tl l), list_helper@[(hd l)])				    
    in
	remove_duplicates_helper(list, [])
    end
							   
(* --- PROBLEMS --- *)
(* is_older : date * date -> bool *)
(* takes two dates and evaluates to true or false. It evaluates to true if
the first argument is a date that comes before the second argument. (If the two dates are the same,
the result is false.) *)
fun is_older (date1 : (int * int * int), date2 : (int * int * int)) =
    is_valid_date(date1) andalso is_valid_date(date2) andalso ((#3 date1) > (#3 date2) orelse ((#3 date1) = (#3 date2) andalso date_to_day_of_year(date1) > date_to_day_of_year(date2)))

(* number_in_month : date list * int -> SOME int xxxxx *)
(* takes a list of dates and a month (i.e. an int) and returns how many dates in the list are in the given month *)
fun number_in_month (dates : (int * int * int) list, month : int) =
    if is_valid_month(month)
    then
	let
	    fun month_occurences (list : (int * int * int) list, occ : int) =
		if list = [] orelse null list
		then occ
		else
		    if (#2 (hd list)) = month
		    then month_occurences(tl list, occ + 1)
		    else month_occurences(tl list, occ)			     
	in
	    SOME (month_occurences(dates, 0))
	end
    else NONE
	
(* number_in_months : dates list * int list -> int *)
(* takes a list of dates and a list of months (i.e. an int list)
and returns the number of dates in the list of dates that are in any of the months in the list of months.
Assume the list of months has no number repeated. *)
fun number_in_months (dates : (int * int * int) list, months : int list) =
    let
	fun number_in_months_helper(months : int list, acc : int) =
	    if dates = [] orelse null dates orelse months = [] orelse null months
	    then acc
	    else number_in_months_helper(tl months, acc + valOf (number_in_month(dates, (hd months))));
    in
	number_in_months_helper(months, 0)
    end

(* dates_in_month : dates list * int -> dates list *)
(* that takes a list of dates and a month (i.e. an int) and returns a
list holding the dates from the argument list of dates that are in the month. The returned list should
contain dates in the order they were originally given. *)						     
fun dates_in_month (dates : (int * int * int) list, month : int) =
    if dates = [] orelse null dates
    then []
    else
	if (#2 (hd dates)) = month
	then (hd dates)::dates_in_month(tl dates, month)
	else dates_in_month(tl dates, month)	

(* dates_in_months : dates list * int list -> dates list *)						 
(* takes a list of dates and a list of months (i.e. an int list)
and returns a list holding the dates from the argument list of dates that are in any of the months in
the list of months. Assume the list of months has no number repeated. Hint: Use your answer to the
previous problem and SML’s list-append operator (@).*)
fun dates_in_months (dates : (int * int * int) list, months : int list) =
    if dates = [] orelse null dates orelse months = [] orelse null months
    then []
    else
	dates_in_month(dates, (hd months))@dates_in_months(dates, (tl months))

(* get_nth : string list * int n -> SOME string *)
(* takes a list of strings and a positive int n and returns the n
th element of the list where the head of the list is 1st. *)
fun get_nth (words : string list, n : int) =
    if words = [] orelse null words
    then NONE
    else if n = 1
    then SOME (hd words)
    else get_nth(tl words, n - 1)

(* date_to_string : date -> string *)
(* takes a date and returns a string of the form September-10-2015
(for example). Use the operator ^ for concatenating strings and the library function Int.toString
for converting an int to a string. For producing the month part, do not use a bunch of conditionals.
Instead, use a list holding 12 strings and your answer to the previous problem. For consistency, use
hyphens exactly as in the example and use English month names: January, February, March, April,
May, June, July, August, September, October, November, December. *)
fun date_to_string (date : (int * int * int)) =
    let
	val months_to_string = ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"]
	fun month_to_string (month : int, months : string list) =
	    if month = 1 then (hd months) else month_to_string(month - 1, tl months)
    in
	month_to_string((#2 date), months_to_string)^"-"^Int.toString((#1 date))^"-"^Int.toString((#3 date))
    end

(* number_before_reaching_sum : int * int list -> int *)
(* takes an int called sum, which you can assume
is positive, and an int list, which you can assume contains all positive numbers, and returns an int.
You should return an int n such that the first n elements of the list add to less than sum, but the first
n + 1 elements of the list add to sum or more. Assume the entire list sums to more than the passed in
value; it is okay for an exception to occur if this is not the case. *)
fun number_before_reaching_sum (sum : int, list : int list) =
    if sum - (hd list) <= 0
    then 0
    else 1 + number_before_reaching_sum(sum - (hd list), tl list)

(* what_month : int -> int *)
(* takes a day of year (i.e., an int between 1 and 365) and returns
what month that day is in (1 for January, 2 for February, etc.). Use a list holding 12 integers and your
answer to the previous problem. *)
fun what_month (day_of_year : int) =
    let
	val days_in_months = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
    in
	number_before_reaching_sum(day_of_year, days_in_months) + 1
    end

(* month_range : int * int -> int list *)
(* takes two days of the year day1 and day2 and returns an int list
[m1,m2,...,mn] where m1 is the month of day1, m2 is the month of day1+1, ..., and mn is the month
of day day2. Note the result will have length day2 - day1 + 1 or length 0 if day1>day2. *)
fun month_range (day1 : int, day2 : int) =
    let
	val month1 = what_month(day1)
	val month2 = what_month(day2)
	fun fill_from_to (n1 : int, n2 : int) =
	    if n1 > n2
	    then []
	    else n1::fill_from_to(n1 + 1, n2)
    in
	if day1 > day2
	then []
	else fill_from_to(month1, month2)
    end
		
(* oldest : dates list -> dates OPTION  *)
(* takes a list of dates and evaluates to an (int*int*int) option. It
evaluates to NONE if the list has no dates else SOME d where the date d is the oldest date in the list. *)
fun oldest (dates : (int * int * int) list) =
    if dates = [] orelse null dates
    then NONE
    else
	let
	    fun oldest_helper(current_oldest : (int * int * int), dates : (int * int * int) list) =
		if dates = [] orelse null dates
		then current_oldest
		else
		    if is_older(current_oldest, hd dates)
		    then oldest_helper(current_oldest, tl dates)
		    else oldest_helper(hd dates, tl dates)
	in
	    SOME (oldest_helper(hd dates, tl dates))
	end

(* cumulative_sum : int list -> int list *)
(* takes a list of ints and returns a list of the partial sums of
these ints. For example, cumulative_sum [12,27,13] = [12,39,52]. Hint: Use a helper function
that takes two arguments. *)
fun cumulative_sum (list : int list) =
    let
	fun cumulative_sum_helper(prev : int, list : int list) =
	    if list = [] orelse null list
	    then []
	    else ((hd list) + prev)::cumulative_sum_helper((hd list) + prev, (tl list))		
    in
	cumulative_sum_helper(0, list)
    end

(* Write functions number_in_months_challenge and dates_in_months_challenge
that are like your solutions to problems 3 and 5 except having a month in the second argument multiple
times has no more effect than having it once. (Hint: Remove duplicates, then use previous work.) *)
						 
(* number_in_months_challenge  *)
fun number_in_months_challenge (dates : (int * int * int) list, months : int list) =
    number_in_months(dates, remove_duplicates(months))

(* dates_in_months_challenge *)
fun dates_in_months_challenge (dates : (int * int * int) list, months : int list) =
    dates_in_months(dates, remove_duplicates(months))
		   
(* reasonable_date : date -> bool *)
(* takes a date and determines if it
describes a real date in the common era. A “real date” has a positive year (year 0 did not exist), a
month between 1 and 12, and a day appropriate for the month. Solutions should properly handle leap
years. Leap years are years that are either divisible by 400 or divisible by 4 but not divisible by 100.
(Do not worry about days possibly lost in the conversion to the Gregorian calendar in the Late 1500s.) *)
fun reasonable_date (date : (int * int * int)) =						 
    is_valid_date(date)

