#lang racket
;; CSE341, Programming Languages, Homework 5

(provide (all-defined-out)) ;; so we can put tests in a second file

;; definition of structures for MUPL programs - Do NOT change
(struct var  (string) #:transparent)  ;; a variable, e.g., (var "foo")
(struct int  (num)    #:transparent)  ;; a constant number, e.g., (int 17)
(struct add  (e1 e2)  #:transparent)  ;; add two expressions
(struct isgreater (e1 e2)    #:transparent) ;; if e1 > e2 then 1 else 0
(struct ifnz (e1 e2 e3) #:transparent) ;; if not zero e1 then e2 else e3
(struct fun  (nameopt formal body) #:transparent) ;; a recursive(?) 1-argument function
(struct call (funexp actual)       #:transparent) ;; function call
(struct mlet (var e body) #:transparent) ;; a local binding (let var = e in body) 
(struct apair   (e1 e2) #:transparent) ;; make a new pair
(struct first   (e)     #:transparent) ;; get first part of a pair
(struct second  (e)     #:transparent) ;; get second part of a pair
(struct munit   ()      #:transparent) ;; unit value -- good for ending a list
(struct ismunit (e)     #:transparent) ;; if e1 is unit then 1 else 0

;; a closure is not in "source" programs; it is what functions evaluate to
(struct closure (env fun) #:transparent) 

;; Problem 1
;; (a)
(define (racketlist->mupllist rlist)
  (cond [(null? rlist) (munit)]
        [else (apair (car rlist) (racketlist->mupllist (cdr rlist)))]))
;; (b)
(define (mupllist->racketlist mlist)
  (cond [(munit? mlist) null]
        [else (cons (apair-e1 mlist) (mupllist->racketlist (apair-e2 mlist)))]))

;; Problem 2

;; lookup a variable in an environment
;; Do NOT change this function
(define (envlookup env str)
  (cond [(null? env) (error "unbound variable during evaluation" str)]
        [(equal? (car (car env)) str) (cdr (car env))]
        [#t (envlookup (cdr env) str)]))

;; Do NOT change the two cases given to you.  
;; DO add more cases for other kinds of MUPL expressions.
;; We will test eval-under-env by calling it directly even though
;; "in real life" it would be a helper function of eval-exp.
(define (eval-under-env e env)
  (cond
    ;; var
    [(var? e) 
         (envlookup env (var-string e))]
    ;; int
    [(int? e) e]
    ;; add
    [(add? e) 
     (let ([v1 (eval-under-env (add-e1 e) env)]
           [v2 (eval-under-env (add-e2 e) env)])
       (if (and (int? v1)
                (int? v2))
           (int (+ (int-num v1) 
                   (int-num v2)))
           (error "MUPL addition applied to non-number")))]
    ;; fun
    [(fun? e)
     (closure env e)]
    ;; isgreater
    [(isgreater? e)
     (let ([v1 (eval-under-env (isgreater-e1 e) env)]
           [v2 (eval-under-env (isgreater-e2 e) env)])
       (if (and (int? v1)
                (int? v2))
           (if (> (int-num v1) (int-num v2))
               (int 1)
               (int 0))
           (error "can't compare MUPL isgreater arguments")))]
    ;; ifnz
    [(ifnz? e)
     (let ([e1 (eval-under-env (ifnz-e1 e) env)]
           [e2 (ifnz-e2 e)]
           [e3 (ifnz-e3 e)])
       (if (= (int-num e1) 0)
           (eval-under-env e3 env)
           (eval-under-env e2 env)))]
    ;; call
    [(call? e)
     ;; Evaluate v1 & v2
     (let ([v1 (eval-under-env (call-funexp e) env)]
           [v2 (eval-under-env (call-actual e) env)])
       ;; Check if v1 is a closure
       (if (closure? v1)
           ;; v1 is a closure, evaluate function body with extended env
           (let* ([function (closure-fun v1)]
                  [body (fun-body function)]
                  [funname (fun-nameopt function)]
                  [funarg (fun-formal function)]
                  [env (closure-env v1)]
                  [newenv (if (null? funname)
                              (cons (cons funarg v2) env)
                              (cons (cons funarg v2) (cons (cons funname v1) env)))])
             (eval-under-env body newenv))
           ;; v1 is not a closure, throw error
           (error "MUPL call first argument doesn't evaluate to a closure")))]
    ;; mlet
    [(mlet? e)
     (let* ([name (mlet-var e)]
            [vname (if (string? name)
                       name
                       (error "MUPL mlet first argument is not a valid string"))]
            [v (eval-under-env (mlet-e e) env)]
            [res (eval-under-env (mlet-body e) (cons (cons vname v) env))])
       res)]
    ;; apair
    [(apair? e)
     (let ([v1 (eval-under-env (apair-e1 e) env)]
           [v2 (eval-under-env (apair-e2 e) env)])
       (apair v1 v2))]
    ;; first
    [(first? e)
     (let ([pair (eval-under-env (first-e e) env)])
       (if (apair? pair)
           (apair-e1 pair)
           (error "MUPL first can't access non apair structure" pair)))]
    ;; second
    [(second? e)
     (let ([pair (eval-under-env (second-e e) env)])
       (if (apair? pair)
           (apair-e2 pair)
           (error "MUPL second can't access non apair structure")))]
    ;; munit
    [(munit? e)
     e]
    ;; ismunit
    [(ismunit? e)
     (if (munit? (eval-under-env (ismunit-e e) env))
         (int 1)
         (int 0))]
    ;; closure
    [(closure? e)
     e]
    ;; default
    [#t (error (format "bad MUPL expression: ~v" e))]))

;; Do NOT change
(define (eval-exp e)
  (eval-under-env e null))
        
;; Problem 3

(define (ifmunit e1 e2 e3)
  (ifnz (ismunit e1) e2 e3))

(define (mlet* bs e2)
  (cond [(null? bs) e2]
        [else
         (let ([current (car bs)])
           (mlet (car current)
                 (cdr current)
                 (mlet* (cdr bs) e2)))]))

(define (ifeq e1 e2 e3 e4)
  (mlet*
   (list (cons "_x" e1) (cons "_y" e2))
   (ifnz (isgreater (var "_x") (var "_y"))
         e4
         (ifnz (isgreater (var "_y") (var "_x"))
               e4
               e3))))

;; Problem 4

(define mupl-filter
  (fun null "_filter"
       (fun "_helper" "_mlist"
                  (ifmunit (var "_mlist")
                           (munit)
                           (ifnz (call (var "_filter") (first (var "_mlist")))
                                 (apair (first (var "_mlist")) (call (var "_helper") (second (var "_mlist"))))
                                 (call (var "_helper") (second (var "_mlist"))))))))

(define mupl-all-gt
  (mlet "filter" mupl-filter
        (fun null "_i"
             (fun null "_mlist"
                  (mlet "_greater-than-i"
                        (fun null "_that"
                             (isgreater (var "_that") (var "_i")))
                        (call (call (var "filter") (var "_greater-than-i")) (var "_mlist")))))))

;; Challenge Problem

(struct fun-challenge (nameopt formal body freevars) #:transparent) ;; a recursive(?) 1-argument function

;; We will test this function directly, so it must do
;; as described in the assignment
;(define (compute-free-vars e)
;  (cond [(var? e) (e)]
;        [(int? e) (e)]
;        [(add? e)
;         (add
;          (compute-free-vars (add-e1 e))
;          (compute-free-vars (add-e2 e)))]
;        [(isgreater? e)
;         (isgreater
;          (compute-free-vars (isgreater-e1 e))
;          (compute-free-vars (isgreater-e2 e)))]
;        [(ifnz? e)
;         (ifnz
;          (compute-free-vars (ifnz-e1 e))
;          (compute-free-vars (ifnz-e2 e))
;          (compute-free-vars (ifnz-e3 e)))]
;        [(fun? e)
;         (letrec ([helper (lambda (e vars freevars)
;                            (cond [(var? e)
;                                   (if (set-member? vars (var-string e))
;                                       (freevars)
;                                       (set-add freevars (var-string e)))]
;                                  [(add? e)
;                                   (set-union
;                                    (helper (add-e1 e) vars freevars)
;                                    (helper (add-e2 e) vars freevars))]
;                                  [(isgreater? e)
;                                   (set-union
;                                    (helper (isgreater-e1 e) vars freevars)
;                                    (helper (isgreater-e2 e) vars freevars))]
;                                  [(ifnz? e)
;                                   (set-union
;                                    (helper (ifnz-e1 e) vars freevars)
;                                    (helper (ifnz-e2 e) vars freevars)
;                                    (helper (ifnz-e3 e) vars freevars))]
;                                  [(apair? e)
;                                   (set-union
;                                    (helper (apair-e1 e) vars freevars)
;                                    (helper (apair-e2 e) vars freevars))]
;                                  [(first? e)
;                                   (helper (first-e e) vars freevars)]
;                                  [(second? e)
;                                   (helper (second-e e) vars freevars)]
;                                  [(ismunit? e)
;                                   (helper (ismunit-e e) vars freevars)]
;                                  [else freevars]))])
;           (fun-challenge
;            (fun-nameopt e)
;            (fun-formal e)
;            (compute-free-vars (fun-body e))
;            (helper (fun-body e) (set (fun-nameopt e) (fun-formal e)) (set))))]
;        [(call? e)
;         (call
;          (compute-free-vars (call-funexp e))
;          (compute-free-vars (call-actual e)))]
;        [(mlet? e)
;         (mlet
;          (mlet-var e)
;          (compute-free-vars (mlet-e e))
;          (compute-free-vars (mlet-body e)))]
;        [(apair? e)
;         (apair
;          (compute-free-vars (apair-e1 e))
;          (compute-free-vars (apair-e2 e)))]
;        [(first? e)
;         (first
;          (compute-free-vars (first-e e)))]
;        [(second? e)
;         (second
;          (compute-free-vars (second-e e)))]
;        [(munit? e) (munit)]
;        [(ismunit? e)
;         (ismunit
;          (compute-free-vars (ismunit-e e)))]))

;; Partially helped by AI
;; Fonction pour calculer les variables libres dans une expression
;; e: l'expression à analyser
;; vars: ensemble des variables liées
;; Retourne un ensemble de chaînes représentant les variables libres
(define (free-vars-in-expr e vars)
  (cond
    ;; Cas d'une variable : vérifier si elle est libre
    [(var? e)
     (if (set-member? vars (var-string e))
         (set) ; Si la variable est liée, elle n'est pas libre
         (set (var-string e))) ; Sinon, elle est libre
     ]
    ;; Cas d'un entier : pas de variables libres
    [(int? e) (set)]
    ;; Cas d'une addition : union des variables libres des deux sous-expressions
    [(add? e)
     (set-union (free-vars-in-expr (add-e1 e) vars)
                (free-vars-in-expr (add-e2 e) vars))]
    ;; Cas de isgreater : union des variables libres des deux sous-expressions
    [(isgreater? e)
     (set-union (free-vars-in-expr (isgreater-e1 e) vars)
                (free-vars-in-expr (isgreater-e2 e) vars))]
    ;; Cas de ifnz : union des variables libres des trois sous-expressions
    [(ifnz? e)
     (set-union (free-vars-in-expr (ifnz-e1 e) vars)
                (set-union (free-vars-in-expr (ifnz-e2 e) vars)
                           (free-vars-in-expr (ifnz-e3 e) vars)))]
    ;; Cas d'un appel de fonction : union des variables libres des deux sous-expressions
    [(call? e)
     (set-union (free-vars-in-expr (call-funexp e) vars)
                (free-vars-in-expr (call-actual e) vars))]
    ;; Cas de mlet : ajouter la variable liée aux variables locales et calculer les variables libres
    [(mlet? e)
     (let ([new-vars (set-add vars (mlet-var e))])
       (set-union (free-vars-in-expr (mlet-e e) vars)
                  (free-vars-in-expr (mlet-body e) new-vars)))]
    ;; Cas de apair : union des variables libres des deux sous-expressions
    [(apair? e)
     (set-union (free-vars-in-expr (apair-e1 e) vars)
                (free-vars-in-expr (apair-e2 e) vars))]
    ;; Cas de first : variables libres de la sous-expression
    [(first? e) (free-vars-in-expr (first-e e) vars)]
    ;; Cas de second : variables libres de la sous-expression
    [(second? e) (free-vars-in-expr (second-e e) vars)]
    ;; Cas de munit : pas de variables libres
    [(munit? e) (set)]
    ;; Cas de ismunit : variables libres de la sous-expression
    [(ismunit? e) (free-vars-in-expr (ismunit-e e) vars)]
    ;; Cas par défaut
    [else (set)]))

;; Fonction principale pour transformer une expression en remplaçant fun par fun-challenge
;; et en calculant les variables libres
(define (compute-free-vars e)
  (cond
    ;; Cas d'une variable : retourner la variable elle-même
    [(var? e) e]
    ;; Cas d'un entier : retourner l'entier lui-même
    [(int? e) e]
    ;; Cas d'une addition : transformer récursivement les sous-expressions
    [(add? e)
     (add (compute-free-vars (add-e1 e))
          (compute-free-vars (add-e2 e)))]
    ;; Cas de isgreater : transformer récursivement les sous-expressions
    [(isgreater? e)
     (isgreater (compute-free-vars (isgreater-e1 e))
                (compute-free-vars (isgreater-e2 e)))]
    ;; Cas de ifnz : transformer récursivement les sous-expressions
    [(ifnz? e)
     (ifnz (compute-free-vars (ifnz-e1 e))
           (compute-free-vars (ifnz-e2 e))
           (compute-free-vars (ifnz-e3 e)))]
    ;; Cas d'une fonction : calculer les variables libres et créer un fun-challenge
    [(fun? e)
     (let* ([formal (fun-formal e)]
            [nameopt (fun-nameopt e)]
            [body (fun-body e)]
            ;; Calculer les variables libres dans le corps de la fonction
            ;; en ajoutant le paramètre formel et le nom optionnel de la fonction aux variables liées
            [bound-vars (if (null? nameopt)
                            (set formal)
                            (set-add (set formal) nameopt))]
            [freevars (free-vars-in-expr body bound-vars)])
       ;; Créer un fun-challenge avec les variables libres calculées
       (fun-challenge nameopt formal (compute-free-vars body) freevars))]
    ;; Cas d'un appel de fonction : transformer récursivement les sous-expressions
    [(call? e)
     (call (compute-free-vars (call-funexp e))
           (compute-free-vars (call-actual e)))]
    ;; Cas de mlet : transformer récursivement les sous-expressions
    [(mlet? e)
     (mlet (mlet-var e)
           (compute-free-vars (mlet-e e))
           (compute-free-vars (mlet-body e)))]
    ;; Cas de apair : transformer récursivement les sous-expressions
    [(apair? e)
     (apair (compute-free-vars (apair-e1 e))
            (compute-free-vars (apair-e2 e)))]
    ;; Cas de first : transformer récursivement la sous-expression
    [(first? e)
     (first (compute-free-vars (first-e e)))]
    ;; Cas de second : transformer récursivement la sous-expression
    [(second? e)
     (second (compute-free-vars (second-e e)))]
    ;; Cas de munit : retourner munit
    [(munit? e) (munit)]
    ;; Cas de ismunit : transformer récursivement la sous-expression
    [(ismunit? e)
     (ismunit (compute-free-vars (ismunit-e e)))]
    ;; Cas par défaut
    [else e]))

;; Do NOT share code with eval-under-env because that will make grading
;; more difficult, so copy most of your interpreter here and make minor changes
(define (eval-under-env-c e env)
  (cond
    ;; var
    [(var? e) 
         (envlookup env (var-string e))]
    ;; int
    [(int? e) e]
    ;; add
    [(add? e) 
     (let ([v1 (eval-under-env (add-e1 e) env)]
           [v2 (eval-under-env (add-e2 e) env)])
       (if (and (int? v1)
                (int? v2))
           (int (+ (int-num v1) 
                   (int-num v2)))
           (error "MUPL addition applied to non-number")))]
    ;; fun
    [(fun? e)
     (let* ([f (compute-free-vars e)]
            [freevars (fun-challenge-freevars f)]
            [filtered-env (filter (lambda (binding)
                                    (set-member? freevars (car binding))) env)])
       (closure filtered-env e))]
    ;; isgreater
    [(isgreater? e)
     (let ([v1 (eval-under-env (isgreater-e1 e) env)]
           [v2 (eval-under-env (isgreater-e2 e) env)])
       (if (and (int? v1)
                (int? v2))
           (if (> (int-num v1) (int-num v2))
               (int 1)
               (int 0))
           (error "can't compare MUPL isgreater arguments")))]
    ;; ifnz
    [(ifnz? e)
     (let ([e1 (eval-under-env (ifnz-e1 e) env)]
           [e2 (ifnz-e2 e)]
           [e3 (ifnz-e3 e)])
       (if (= (int-num e1) 0)
           (eval-under-env e3 env)
           (eval-under-env e2 env)))]
    ;; call
    [(call? e)
     ;; Evaluate v1 & v2
     (let ([v1 (eval-under-env (call-funexp e) env)]
           [v2 (eval-under-env (call-actual e) env)])
       ;; Check if v1 is a closure
       (if (closure? v1)
           ;; v1 is a closure, evaluate function body with extended env
           (let* ([function (closure-fun v1)]
                  [body (fun-body function)]
                  [funname (fun-nameopt function)]
                  [funarg (fun-formal function)]
                  [env (closure-env v1)]
                  [newenv (if (null? funname)
                              (cons (cons funarg v2) env)
                              (cons (cons funarg v2) (cons (cons funname v1) env)))])
             (eval-under-env body newenv))
           ;; v1 is not a closure, throw error
           (error "MUPL call first argument doesn't evaluate to a closure")))]
    ;; mlet
    [(mlet? e)
     (let* ([name (mlet-var e)]
            [vname (if (string? name)
                       name
                       (error "MUPL mlet first argument is not a valid string"))]
            [v (eval-under-env (mlet-e e) env)]
            [res (eval-under-env (mlet-body e) (cons (cons vname v) env))])
       res)]
    ;; apair
    [(apair? e)
     (let ([v1 (eval-under-env (apair-e1 e) env)]
           [v2 (eval-under-env (apair-e2 e) env)])
       (apair v1 v2))]
    ;; first
    [(first? e)
     (let ([pair (eval-under-env (first-e e) env)])
       (if (apair? pair)
           (apair-e1 pair)
           (error "MUPL first can't access non apair structure" pair)))]
    ;; second
    [(second? e)
     (let ([pair (eval-under-env (second-e e) env)])
       (if (apair? pair)
           (apair-e2 pair)
           (error "MUPL second can't access non apair structure")))]
    ;; munit
    [(munit? e)
     e]
    ;; ismunit
    [(ismunit? e)
     (if (munit? (eval-under-env (ismunit-e e) env))
         (int 1)
         (int 0))]
    ;; closure
    [(closure? e)
     e]
    ;; default
    [#t (error (format "bad MUPL expression: ~v" e))]))

;; Do NOT change this
(define (eval-exp-c e)
  (eval-under-env-c (compute-free-vars e) null))
