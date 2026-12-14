#lang racket

(require "../../../ctcs/configurable.rkt"
         "../../../ctcs/precision-config.rkt"
         "../../../ctcs/common.rkt")

;; the actions that can be performed on an account

;; the result plus action setup makes unit testing convenient and effective
;; but is useless for the actual script.
(define/ctc-helper (action/c x/c)
  (list/c x/c (-> any)))

(define/ctc-helper exit/c
  (contract-with-generator
   (-> natural-number/c none/c)
   (λ (fuel)
     (get-random-element
      (list (λ (x) (control k x)))))))

(provide
 (rename-out [to-html to-html/t]))

(provide/configurable-contract
 [name->path
  ([max   (->* (pathable-string/c) (#:kind (or/c 'html pathable-string/c #f)) path?)]
   [types (->* (string?) (#:kind string?) path?)])]

 [write
  ([max   (-> balanced-account/c (-> void?))]
   [types (-> account/c (-> void?))])]

 [update
  ([max   (-> account/c my-date/c account/c)]
   [types (-> account/c my-date/c account/c)])]

 [monthly-deductions
  ([max   (-> account/c my-date/c void?)]
   [types (-> account/c my-date/c void?)])]

 [move-forward
  ([max   (-> account/c my-date/c void?)]
   [types (-> account/c my-date/c void?)])]

 [new-account/2
  ([max (-> exit/c pathable-string/c (action/c account/c))]
   [types (-> procedure? string? (action/c account/c))])]

 [deposit
  ;; consumes command-line arguments to deposit amount
  ([max (arrow*-with-exercise (list balanced-account/c my-date/c string-amount/c) (listof string?) (action/c account/c))]
   [types (->* (account/c my-date/c string?) () #:rest (listof string?) (action/c account/c))])]

 [withdraw
  ;; consumes commad-line arguments to withdraw amount
  ([max (arrow*-with-exercise (list balanced-account/c my-date/c string-amount/c) (listof string?) (action/c account/c))]
   [types (->* (account/c my-date/c string?) () #:rest (listof string?) (action/c account/c))])]

 [write-check
  ;; consumes commad-line arguments to record a check at amount
  ([max (arrow*-with-exercise (list balanced-account/c my-date/c string-amount/c) (listof string?) (action/c account/c))]
   [types (->* (account/c my-date/c string?) () #:rest (listof string?) (action/c account/c))])]

 [create-check
  ;; consumes commad-line arguments to record a check at amount
  ([max (-> account/c string? (action/c string?))]
   [types (-> account/c string? (action/c string?))])]

 [show-balance
  ([max (arrow*-with-exercise (list account/c my-date/c) (listof any/c) (action/c amount?))]
   [types (->* (account/c my-date/c) () #:rest any/c (action/c amount?))])]

 [to-html
  ([max (arrow*-with-exercise (list account/c my-date/c)
                                      #:optional-kws (list (cons '#:open string?))
                                      (listof any/c)
                                      (action/c any/c))]
   [types (->* (account/c my-date/c) () #:rest any/c (action/c any/c))])])

;; ---------------------------------------------------------------------------------------------------
(require "date.rkt")
(require "data.rkt")
(require "file-io.rkt")
(require "html.rkt")
(require racket/control)
(require (only-in xml xexpr->xml display-xml/content))

(module+ test
  (require rackunit)
  (current-seconds/maybe-fake (thunk 1784630918)))

;; ---------------------------------------------------------------------------------------------------
;                                                   
;                                                   
;            ;                                      
;            ;                                      
;    ;;;   ;;;;;   ;;;    ;;;;  ;;;;    ;;;;   ;;;  
;   ;   ;    ;    ;; ;;   ;;  ;     ;  ;;  ;  ;;  ; 
;   ;        ;    ;   ;   ;         ;  ;   ;  ;   ;;
;    ;;;     ;    ;   ;   ;      ;;;;  ;   ;  ;;;;;;
;       ;    ;    ;   ;   ;     ;   ;  ;   ;  ;     
;   ;   ;    ;    ;; ;;   ;     ;   ;  ;; ;;  ;     
;    ;;;     ;;;   ;;;    ;      ;;;;   ;;;;   ;;;; 
;                                          ;        
;                                       ;  ;        
;                                        ;;         

(define (name->path name #:kind (proper-or-html #false))
  (define file-name (if proper-or-html (~a name "." proper-or-html) (~a "." name ".act")))
  (build-path file-name))

(define [(write account)]
  (define file-name (name->path (account-name account)))
  (with-output-to-file file-name #:exists 'replace (λ () (account-writer account))))

(module+ test
  (check-equal? (name->path "name") (build-path ".name.act"))
  (check-equal? (name->path "n" #:kind "h") (build-path "n.h"))

  (define [checking0 (first-check-no 0)]
    (account "checking" '() 0 (today) '() first-check-no '()))

  (define checking     [checking0])
  
  (check-true (let ([file-name (name->path (account-name checking))])
                (dynamic-wind
                 void
                 (λ () (void? [(write checking)]))
                 (λ () (delete-file file-name)))) "dumb check"))


;                       
;                       
;                       
;                       
;   ; ;;    ;;;  ;     ;
;   ;;  ;  ;;  ; ;     ;
;   ;   ;  ;   ;; ; ; ; 
;   ;   ;  ;;;;;; ; ; ; 
;   ;   ;  ;      ;; ;; 
;   ;   ;  ;      ;; ;; 
;   ;   ;   ;;;;   ; ;  
;                       
;                       
;                       

(define ALREADY-EXISTS "An account with this name already exists.\n")

#; {(Natural -> α)  String -> Void}
;; the α is Tim Griffin's continuation trick (argh)
(define (new-account/2 exit-for-testing name #:last-check (last 0))
  (define a (account name '() 0 (today) '() last '[]))
  (define (effect)
    (define file-name (name->path name))
    (when (file-exists? file-name)
      (printf ALREADY-EXISTS)
      (exit-for-testing 1))
    (with-output-to-file file-name (λ () (account-writer a))))
  (list a effect))

;                                                                                                    
;              ;      ;                                     ;                                        
;              ;      ;           ;;;                       ;        ;                           ;   
;              ;      ;          ;                          ;        ;                           ;   
;   ;;;;    ;;;;   ;;;;          ;             ;;;   ;   ;  ;;;;   ;;;;;   ;;;;  ;;;;    ;;;   ;;;;; 
;       ;  ;; ;;  ;; ;;          ;;           ;   ;  ;   ;  ;; ;;    ;     ;;  ;     ;  ;;  ;    ;   
;       ;  ;   ;  ;   ;          ;;           ;      ;   ;  ;   ;    ;     ;         ;  ;        ;   
;    ;;;;  ;   ;  ;   ;         ;  ; ;         ;;;   ;   ;  ;   ;    ;     ;      ;;;;  ;        ;   
;   ;   ;  ;   ;  ;   ;         ;  ;;;            ;  ;   ;  ;   ;    ;     ;     ;   ;  ;        ;   
;   ;   ;  ;; ;;  ;; ;;         ;;  ;         ;   ;  ;   ;  ;; ;;    ;     ;     ;   ;  ;;       ;   
;    ;;;;   ;;;;   ;;;;          ;;; ;         ;;;    ;;;;  ;;;;     ;;;   ;      ;;;;   ;;;;    ;;; 
;                                                                                                    
;                                                                                                    
;                                                                                                    

#; {{U + -} -> (Account Date Amount Any ... -> Account)}
(define ((make-d/w how) account date  a . msg)
  (define amount
    (match a
      [(argv-amount> b) b]
      [_
       (error 'xmanage "amount expected, found ~a" a)]))
  (define history (account-recents account))
  (define delta   (how 0 amount))
  (define action  (dw (align (string-join msg)) date delta))
  (set-account-recents! account (cons action history))
  (list account (write account)))

#; (Account Date Amount String -> Void)
;; effect: record a deposit
(define deposit (make-d/w +))

#; (Account Date Amount String -> Void)
;; effect: record a non-check withdrawl
(define withdraw (make-d/w -))

#; (Account Date Amount String ... -> Void)
;; EFFECT confirm check writing action with a print to console 
(define (write-check account date amount . purpose)
  (match-define (list the-check bump) (create-check account (string-join purpose)))
  (match-define (list account+  do) (withdraw account date amount the-check))
  (define (ackn) (printf "Check No. ~a Today: ~a~n" (account-check-no account) (today)))
  ;; increment check# only when ready to write a successful subtraction
  (list account+ (λ () (bump) (do) (ackn))))

#; [Account String -> String]
;; create entry for a check in `acc` 
;; EFFECT increase check number in account 
(define (create-check acc purpose)
  (define x (+ (account-check-no acc) 1))
  (define !
    (if (equal? (string-trim purpose) "")
        (λ () (eprintf "warning: the purpose statement is missing\n"))
        void))
  (list (~a x " " purpose) (lambda () (!) (set-account-check-no! acc x))))

;; ---------------------------------------------------------------------------------------------------

;                                                   
;   ;                                               
;   ;             ;;;                               
;   ;               ;                               
;   ;;;;   ;;;;     ;    ;;;;   ; ;;    ;;;    ;;;  
;   ;; ;;      ;    ;        ;  ;;  ;  ;;  ;  ;;  ; 
;   ;   ;      ;    ;        ;  ;   ;  ;      ;   ;;
;   ;   ;   ;;;;    ;     ;;;;  ;   ;  ;      ;;;;;;
;   ;   ;  ;   ;    ;    ;   ;  ;   ;  ;      ;     
;   ;; ;;  ;   ;    ;    ;   ;  ;   ;  ;;     ;     
;   ;;;;    ;;;;     ;;   ;;;;  ;   ;   ;;;;   ;;;; 
;                                                   
;                                                   
;                                                   

(define (show-balance a _date . _others)
  (define b (+ (transactions->balance (account-recents a)) (account-balance a)))
  (list b (λ () (printf "Current balance: ~a\n" (amount->decimal-string b)))))

;                                            
;                     ;                      
;                     ;           ;          
;                     ;           ;          
;   ;   ;  ;;;;    ;;;;  ;;;;   ;;;;;   ;;;  
;   ;   ;  ;; ;;  ;; ;;      ;    ;    ;;  ; 
;   ;   ;  ;   ;  ;   ;      ;    ;    ;   ;;
;   ;   ;  ;   ;  ;   ;   ;;;;    ;    ;;;;;;
;   ;   ;  ;   ;  ;   ;  ;   ;    ;    ;     
;   ;   ;  ;; ;;  ;; ;;  ;   ;    ;    ;     
;    ;;;;  ;;;;    ;;;;   ;;;;    ;;;   ;;;; 
;          ;                                 
;          ;                                 
;          ;                                 

(define (update account action-date)
  (define last-date (account-balance-date account))
  (when (next-month? last-date action-date)
    (monthly-deductions account action-date)
    (move-forward account action-date))
  account)

#; {Account Date -> Void}
(define (monthly-deductions account action-date)
  (for ([d (account-special account)])
    (define nu-dw (dw (first d) action-date (second d)))
    (set-account-recents! account (cons nu-dw (account-recents account)))))

#;{Account Date -> Void}
;; EFFECT: modify account by moving the charges since account-date to history
(define (move-forward account action-date)
  (define-values (balance history)
    (for/fold ([balance (account-balance account)]
               [history (account-history account)])
              ([r (account-recents account)])
      (values (+ (dw-amount r) balance)
              (cons r history))))
  (set-account-recents! account '())
  (set-account-history! account history)
  (set-account-balance-date! account action-date)
  (set-account-balance! account balance))

(module+ test
  
  (define 100purpose "one deposit")
  (define 50purpose  "one withdrawal")
  (define 25purpose  "one check written")  

  (define (one-recent-plus-100 A (d "100.00") (msg 100purpose))
    (match A
      [(list name recents balance date history)
       (define dw (list (align msg) '(2026 10 4) d))
       (list name (cons dw recents) balance date history)]))
  
  (define (Achecking0 (x 0))
    (account->A (checking0 x)))
  (define A+100        (one-recent-plus-100 (Achecking0)))
  (define A+100chk     (A->account A+100 0))
  (define Acopied  (struct-copy account A+100chk))
  (define nextdate '(2026 11 4))
  (define exp (account "checking" '() 100  nextdate (account-recents A+100chk) 0 '[]))
  (define imperative-result (update Acopied nextdate))
  (check-equal? imperative-result exp "update: check return")
  (check-equal? Acopied exp "update: check effect"))


  
;                                            
;                            ;               
;                            ;               
;                            ;               
;    ;;;;   ;;;   ; ;;    ;;;;   ;;;    ;;;; 
;    ;;  ; ;;  ;  ;;  ;  ;; ;;  ;;  ;   ;;  ;
;    ;     ;   ;; ;   ;  ;   ;  ;   ;;  ;    
;    ;     ;;;;;; ;   ;  ;   ;  ;;;;;;  ;    
;    ;     ;      ;   ;  ;   ;  ;       ;    
;    ;     ;      ;   ;  ;; ;;  ;       ;    
;    ;      ;;;;  ;   ;   ;;;;   ;;;;   ;    
;                                            
;                                            
;                                            

#; {Account Date -> Void}
(define (to-html a my-dste #:open (open "open") . _other)
  (define page:xml (xexpr->xml (account-to-html a)))
  (define file     (name->path (account-name a) #:kind 'html))
  (list '_
        (λ ()
          (with-output-to-file file #:exists 'replace (lambda () (display-xml/content page:xml)))
          (system (~a open " " (path->string file)))
          (sleep 1))))

;                                     
;                                     
;     ;                    ;          
;     ;                    ;          
;   ;;;;;   ;;;    ;;;   ;;;;;   ;;;  
;     ;    ;;  ;  ;   ;    ;    ;   ; 
;     ;    ;   ;; ;        ;    ;     
;     ;    ;;;;;;  ;;;     ;     ;;;  
;     ;    ;          ;    ;        ; 
;     ;    ;      ;   ;    ;    ;   ; 
;     ;;;   ;;;;   ;;;     ;;;   ;;;  
;                                     
;                                     
;                                     

(module+ test
  #; {String -> Account}
  ;; EFFECT run the effect of making a new account 
  (define (run-new-account/2 name)
    (prompt 
     (match-define (list a do) (new-account/2 (λ (x) (control k x)) name))
     (do)
     a))

  #; {Procedure Any ... -> Any}
  (define (run f . others)
    (match-define (list r _) (apply f others))
    r)

  #; {(Account #:file-to-be-created Any ... -> [List Any (-> Void)])}
  (define (run-for-effect f  a #:file-to-be-created (fn (name->path (account-name a))) . others)
    (match-define (list _ do) (apply f a others))
    (dynamic-wind
     (λ ()
       (delete-directory/files fn #:must-exist? #false))
     (λ ()
       (begin0
         (with-output-to-string do)
         (check-true (file-exists? fn))))
     (λ ()
       (sleep .1)
       (delete-file fn)))))

;; ---------------------------------------------------------------------------------------------------
(module+ test ;; new account
  (define TTT "ttt")

  (check-match (dynamic-wind
                (λ ()
                  (define a (run-new-account/2 TTT))
                  (check-equal? (run show-balance a (today)) 0)
                  (check-equal? (with-output-to-string (λ () [(second (show-balance a (today)))]))
                                "Current balance: 0.00\n"))

                (λ ()
                  ;; re-create to trigger failure
                  (with-output-to-string (λ () (check-equal? (run-new-account/2 TTT) 1))))
   
                (λ ()
                  (delete-file (name->path TTT))))
               
               (pregexp ALREADY-EXISTS)))
;; ---------------------------------------------------------------------------------------------------
(module+ test ;; testing deposits, withdrawals, and check writing
  (define 2day '(2026 10 4))

  (define A            (account->A checking))
  (define Achk         (A->account A 0))

  (check-equal? (run deposit (struct-copy account Achk) 2day "100.00" 100purpose) A+100chk)

  
  (define (one-recent-minus-100 A)
    (match A
      [(list name recents balance date history)
       (define dw (list (align 50purpose) '(2026 10 4) "-50.00"))
       (list name (cons dw recents) balance date history)]))
  
  (define A+100-50     (one-recent-minus-100 (one-recent-plus-100 (Achecking0))))
  (define A+100-50chk  (A->account A+100-50 0))
  
  (check-equal? (run withdraw (struct-copy account A+100chk) 2day "50.00" 50purpose) A+100-50chk)
  (define 1-25purpose  (~a (add1 (account-check-no A+100chk)) " " 25purpose
                           ;; the next line cheats: 30 comes from actions.rkt
                           #:max-width 30 #:min-width 30 #:left-pad-string " "))
  (define A+100+25    (one-recent-plus-100 (one-recent-plus-100 (Achecking0 1)) "-25.00" 1-25purpose))
  (define A+100+25chk  (A->account A+100+25 1))

  (define a1 (struct-copy account A+100+25chk))
  ;; the effect is delayed until `main` allows it
  (set-account-check-no! a1 0)
  (check-equal? (run write-check (struct-copy account A+100chk) 2day "25.00" 25purpose) a1))
                

;; ---------------------------------------------------------------------------------------------------
(module+ test ;; check that it creates the account file and prints confirmation message to STDOUT 
  (check-match (run-for-effect write-check (struct-copy account A+100chk) 2day "25.00" 25purpose)
               (pregexp "Check No.")))
;; ---------------------------------------------------------------------------------------------------
(module+ test ;; check that it creates the HTML file
  (define a2 (struct-copy account A+100chk))
  (define f1 (name->path (account-name a2) #:kind "html"))
  (check-equal? (run-for-effect (λ x (apply to-html #:open "ls" x)) a2 2day #:file-to-be-created f1)
                (~a (path->string f1) "\n"))

  (define a3 (struct-copy account A+100chk))
  #;(check-exn #px"amount expected" (λ () (run write-check a 2day "-1.00" 25purpose)))
  (check-equal? a3 A+100chk "the account remains unmodified due to bad amount"))

;; ---------------------------------------------------------------------------------------------------
#;(module+ test ;; error checking
    (check-exn #px"amount expected"
               (λ () (run deposit (struct-copy account Achk) 2day "1h" "6" 100purpose))))

;; ---------------------------------------------------------------------------------------------------
(module+ test ;; tests for balance
  (check-equal? (run show-balance Achk 2day) 0)
  (check-equal? (run show-balance A+100chk 2day) 100)
  (check-equal? (run show-balance A+100+25chk 2day) 75))
