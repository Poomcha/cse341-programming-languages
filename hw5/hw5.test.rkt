#lang racket

(require "hw5.rkt")

; This file uses Racket's unit-testing framework, which is convenient but not required of you.

; Note we have provided [only] 3 tests, but you can't run them until do some of the assignment.
; You will want more tests.

(require rackunit)

(define tests
  (test-suite
   "Homework 5 Tests"

   (check-exn (lambda (x) (string=? (exn-message x) "MUPL addition applied to non-number"))
              (lambda () (eval-exp (add (int 2) (munit))))
              "add bad argument")
   ;; Problem 1
   ;; (a)
   (check-equal?
    (racketlist->mupllist (list (int 10) (int 9) (int 15)))
    (apair (int 10) (apair (int 9) (apair (int 15) (munit)))))
   ;; (b)
   (check-equal?
    (mupllist->racketlist (apair (int 10) (apair (int 9) (apair (int 15) (munit)))))
    (list (int 10) (int 9) (int 15)))
   ;; Problem 2
   ;; var
   (check-equal?
    (eval-under-env (var "foo") (list (cons "foo" (int 5)))) (int 5))
   ;; int
   (check-equal?
    (eval-exp (int 17)) (int 17))
   ;; add
   (check-equal? (eval-exp (add (int 2) (int 2))) (int 4) "add simple test")
   ;; fun
   (check-equal?
    (eval-under-env (fun "fun1" "arg1" (add (int 1) (var "arg1"))) (list (cons "foo" (int 1))))
    (closure (list (cons "foo" (int 1))) (fun "fun1" "arg1" (add (int 1) (var "arg1")))))
   ;; isgreater
   (let ([five (int 5)]
         [sevn (int 7)])
     (and
      (check-equal? (eval-exp (isgreater five sevn)) (int 0))
      (check-equal? (eval-exp (isgreater sevn five)) (int 1))
      (check-equal? (eval-exp (isgreater sevn sevn)) (int 0))))
   ;; ifnz
   (let ([zero (int 0)]
         [nzro (int 1)])
     (check-equal? (eval-exp (ifnz zero zero nzro)) nzro)
     (check-equal? (eval-exp (ifnz nzro zero nzro)) zero))
   ;; call
   (let ([f (fun "func" "arg" (add (int 1) (var "arg")))])
     (check-equal? (eval-exp (call f (int 4))) (int 5)))
   ;; mlet
   (check-equal?
    (eval-exp (mlet "arg" (int 5) (add (var "arg") (int 1))))
    (int 6))
   ;; apair
   (check-equal?
    (eval-exp (apair (int 1) (int 2))) (apair (int 1) (int 2)))
   ;; first
   (check-equal?
    (eval-exp (first (apair (int 1) (int 2)))) (int 1))
   ;; second
   (check-equal?
    (eval-exp (second (apair (int 1) (int 2)))) (int 2))
   ;; munit
   (check-equal? (eval-exp (munit)) (munit))
   ;; ismunit
   (check-equal? (eval-exp (ismunit (munit))) (int 1))
   ;; closure
   ;; trivial
   ;; Bad MUPL expresssion
   ;; trivial
   ;; Problem 3
   ;; (a)
   (let ([one (int 1)]
         [two (int 2)])
     (and
      (check-equal? (eval-exp (ifmunit (munit) one two)) one)
      (check-equal? (eval-exp (ifmunit two one two))     two)))
   ;; (b)
   (let* ([one (int 1)]
          [two (int 2)]
          [bs (list (cons "one" one) (cons "two" two))])
     (check-equal? (eval-exp (mlet* bs (add (var "one") (var "two")))) (int 3)))
   ;; (c)
   (let ([one (int 1)]
         [two (int 2)])
     (and
      (check-equal? (eval-exp (ifeq one two one two)) two)
      (check-equal? (eval-exp (ifeq one one two one)) two)))
   ;; Problem 4
   ;; (a)
   (check-equal? (mupllist->racketlist
                  (eval-exp (call (call mupl-filter (fun "f" "arg" (ifnz (isgreater (int 10) (var "arg")) (int 0) (int 1))))
                                  (racketlist->mupllist null))))
                 null
                 "provided combined test using problems 1, 2, and 4")
   (check-equal? (mupllist->racketlist
                  (eval-exp (call (call mupl-filter (fun "f" "arg" (ifnz (isgreater (int 10) (var "arg")) (int 0) (int 1))))
                                  (racketlist->mupllist 
                                   (list (int 10) (int 9) (int 15))))))
                 (list (int 10) (int 15))
                 "provided combined test using problems 1, 2, and 4")
   ;; (b)
   (check-equal? (mupllist->racketlist
                  (eval-exp (call (call mupl-all-gt (int 9))
                                  (racketlist->mupllist 
                                  (list (int 10) (int 9) (int 15))))))
                 (list (int 10) (int 15))
                 "provided combined test using problems 1, 2, and 4")
   ))
;; Challenge problem tests
(define free-vars-tests
  (test-suite
   "Tests for compute-free-vars"

   ;; Test 1: Fonction sans variables libres
   (check-equal?
    (compute-free-vars (fun "f" "x" (add (var "x") (int 1))))
    (fun-challenge "f" "x" (add (var "x") (int 1)) (set))
    "Fonction sans variables libres")

   ;; Test 2: Fonction avec une variable libre
   (check-equal?
    (compute-free-vars (fun "f" "x" (add (var "x") (var "y"))))
    (fun-challenge "f" "x" (add (var "x") (var "y")) (set "y"))
    "Fonction avec une variable libre")

   ;; Test 3: Fonction avec plusieurs variables libres
   (check-equal?
    (compute-free-vars (fun "f" "x" (add (var "y") (var "z"))))
    (fun-challenge "f" "x" (add (var "y") (var "z")) (set "y" "z"))
    "Fonction avec plusieurs variables libres")

   ;; Test 4: Fonction imbriquée
   (check-equal?
    (compute-free-vars (fun "f" "x" (call (fun null "y" (add (var "x") (var "y"))) (var "z"))))
    (fun-challenge "f" "x" (call (fun-challenge null "y" (add (var "x") (var "y")) (set "x")) (var "z")) (set "z"))
    "Fonction imbriquée avec variables libres")

   ;; Test 5: Fonction avec mlet
   (check-equal?
    (compute-free-vars (fun "f" "x" (mlet "y" (var "z") (add (var "x") (var "y")))))
    (fun-challenge "f" "x" (mlet "y" (var "z") (add (var "x") (var "y"))) (set "z"))
    "Fonction avec mlet et variable libre")

   ;; Test 6: Fonction sans variables libres dans un contexte complexe
   (check-equal?
    (compute-free-vars (fun "f" "x" (ifnz (isgreater (var "x") (int 5)) (var "x") (int 0))))
    (fun-challenge "f" "x" (ifnz (isgreater (var "x") (int 5)) (var "x") (int 0)) (set))
    "Fonction complexe sans variables libres")

   ;; Test 7: Fonction avec une variable libre dans une condition
   (check-equal?
    (compute-free-vars (fun "f" "x" (ifnz (var "y") (var "x") (int 0))))
    (fun-challenge "f" "x" (ifnz (var "y") (var "x") (int 0)) (set "y"))
    "Fonction avec variable libre dans une condition")

   ;; Test 8: Fonction récursive avec variables libres
   (check-equal?
    (compute-free-vars (fun "fact" "n" (ifnz (isgreater (var "n") (int 0))
                                           (call (var "fact") (add (var "n") (int -1)))
                                           (var "acc"))))
    (fun-challenge "fact" "n" (ifnz (isgreater (var "n") (int 0))
                                     (call (var "fact") (add (var "n") (int -1)))
                                     (var "acc"))
               (set "fact" "acc"))
    "Fonction récursive avec variables libres")
   ))
(require rackunit/text-ui)
;; runs the test
(run-tests tests)
(run-tests free-vars-tests)