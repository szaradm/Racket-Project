#lang racket


; sob 22
; car rental management

; object & method

(define car% (class object%
               
             (init-field model number price)
             (field (available #t))
               
             (define/public (get-price) price)
               
             (define/public (change-price new-price)
               (set! price new-price))

             (define/public (rent) (cond
                                     ((equal? available #f) "Car not Available!")
                                     (else (set! available #f) "Pick up your car!")
                                     ))
             (define/public (is-available) available)
             (define/public (return-car) (cond
                                           ((equal? available #t) "Already Available!")
                                           (else (set! available #t) "Return Successful!")
                                           ))                          
               (super-new)
               ))




(define c1 (new car%
                [model "BMW"]
                [number 123]
                [price 70]
                ))

(define c2 (make-object car% "Mercedes" 456 40))
(define c3 (make-object car% "Toyota" 789 10))

(define carlist (list c1 c2 c3))

; testing

(send c1 get-price)
(send c1 change-price 72)
(send c1 get-price)

(send c1 rent)
(send c1 rent)

(send (first carlist) get-price)



; sob 26

;Define a struct type to represent a bank account with the following fields: name,
;surname, ID, balance, interest.


(struct bank (name surname id balance intrest) #:mutable #:transparent)





;Create at least 5 different instances to represent different bank accounts and add
;them in a list


(define b1 (bank "Zahra" "Dehghan" 079 1000000 69))
(define b2 (bank "Parsa" "Dehghan" 001 1000001 70))
(define b3 (bank "Walter" "White" 149 -1000 130))
(define b4 (bank "Jesse" "Pinkman" 179 100 130 ))
(define b5 (bank "Cookie" "Monster" 180 -0.73 70))

(define banklist (list b1 b2 b3 b4 b5))





;a function
;that returns a list of bank accounts that have an overdraft (i.e. the balance is less
;than 0).


(define f1 (λ (x) (cond
                    ((empty? x) `())
                    ((< (bank-balance (first x)) 0) (cons (first x) (f1 (rest x))))
                    (else (f1 (rest x)))
                    )))

;(f1 banklist)





;Another, function will be to return all the bank accounts (with the structs or
;the IDs) that have the same interest. A bank account may have a different interest if
;it is a different type, e.g. a savings account rather than a current account.

(define f2.1 (λ (x y) (cond
                    ((empty? x) `())
                    ((equal? (bank-intrest (first x)) y ) (cons (first x) (f2.1 (rest x) y)))
                    (else (f2.1 (rest x) y))
                    )))

(define f2 (λ (x y) (let ((result (f2.1 x y)))
                      (cond
                        ((equal? result `()) "No Match! Enter New Intrest Rate Please: ")
                        (else result)
                        )
                      
                      )))



(f2 banklist 70)
(f2 banklist 99999)
(f2 banklist 69)




;You can
;add also write functions for creating a new bank account and adding it to the list
;representing the database.

(define f3.1 (λ (x id) (cond
                         ((empty? x) #f)
                         ((equal? (bank-id (first x)) id) #t)
                         (else (f3.1 (rest x) id))


                         ) ))

(define f3 (λ (x) (cond
                    ((bank? x) (cond
                                 ((not(and (string? (bank-name x)) (string? (bank-surname x)))) "Invalid Name or Surname! Please enter a string, Or buy me a PRETZEL:" )
                                 ((not (and (number? (bank-id x)) (number? (bank-balance x)) (number? (bank-intrest x)) )) "Invalid ID or Balance or Intrest! Please enter a number, Or buy me a PRETZEL:")
                                 ((f3.1 banklist (bank-id x)) "ID already exists! Please enter a new ID, Or buy me a PRETZEL:")
                                 (else (set! banklist (cons x banklist)))

                                 )  )
                    (else "Invalid input! Please try again, Or buy me a PRETZEL:")
                    )))
;(f3 (bank "blah" "blah" 123 100 2))
;banklist

;(f3 `(1 2 3))
;banklist

;(f3 (bank "a" "a" 079 1 1))
;banklist

;(f3 (bank "bleh" 12 1 1 1))
;banklist

;(f3 (bank "bleh" "bleh" "blaaah" 1 1))
;banklist




;Also, a function for deleting an account from the database.

(define f4.1 (λ (x id) (cond
                         ((empty? x) #f)
                         ((equal? (bank-id (first x)) id) (first x))
                         (else (f4.1 (rest x) id))
                         ) ))

(define f4 (λ (x) (cond
                    ((equal? (f4.1 banklist x) #f) "User Not Found!")
                    (else (set! banklist (remove (f4.1 banklist x) banklist)))
                    )))

;(f4 079)
;banklist


;(f4 6969)

;Or, a function searching for a given account.

(define f5.1 (λ (x id) (cond
                         ((empty? x) #f)
                         ((equal? (bank-id (first x)) id) (first x))
                         (else (f5.1 (rest x) id))
                         ) ))

(define f5 (λ (x) (cond
                    ((equal? (f5.1 banklist x) #f) "User Not Found!")
                    (else (f5.1 banklist x))
                    )))

;(f5 149)
;(f5 6969)


; GIU PLEASE



; Creating the main window
(define frame
  (new frame%
       [label "Bank Management System"]
       [width 600]
       [height 700]))

; Input fields
(define name-field
  (new text-field%
       [parent frame]
       [label "Name:"]))

(define surname-field
  (new text-field%
       [parent frame]
       [label "Surname:"]))

(define id-field
  (new text-field%
       [parent frame]
       [label "ID:"]))

(define balance-field
  (new text-field%
       [parent frame]
       [label "Balance:"]))

(define interest-field
  (new text-field%
       [parent frame]
       [label "Interest:"]))

; Output area
(define output (new text%))

(define canvas
  (new editor-canvas%
       [parent frame]
       [editor output]
       [min-height 200]))

; Function to display results
(define (display-result result)
  (send output erase)
  (cond
    [(list? result)
     (if (empty? result)
         (send output insert "No accounts found!")
         (for ([account result])
           (send output insert
                 (format "~a\n\n" account))))]
    [else
     (send output insert (format "~a" result))]))

; Display all accounts
(new button%
     [parent frame]
     [label "Display All Accounts"]
     [callback
      (λ (button event)
        (display-result banklist))])

; Display overdraft accounts
(new button%
     [parent frame]
     [label "Overdraft Accounts"]
     [callback
      (λ (button event)
        (display-result (f1 banklist)))])

; Search by interest
(new button%
     [parent frame]
     [label "Search by Interest"]
     [callback
      (λ (button event)
        (define interest
          (string->number
           (send interest-field get-value)))

        (if (number? interest)
            (display-result (f2 banklist interest))
            (display-result "Invalid interest rate!")))])

; Create a new bank account
(new button%
     [parent frame]
     [label "Create Account"]
     [callback
      (λ (button event)
        (define name (send name-field get-value))
        (define surname (send surname-field get-value))
        (define id
          (string->number (send id-field get-value)))
        (define balance
          (string->number (send balance-field get-value)))
        (define interest
          (string->number (send interest-field get-value)))

        (if (or (equal? (string-trim name) "")
                (equal? (string-trim surname) ""))
            (display-result "Enter a name and surname!")
            (let ([result
                   (f3 (bank name surname id balance interest))])
              (if (void? result)
                  (display-result "Account created successfully!")
                  (display-result result)))))])

; Delete an account
(new button%
     [parent frame]
     [label "Delete Account"]
     [callback
      (λ (button event)
        (define id
          (string->number (send id-field get-value)))

        (if (number? id)
            (let ([result (f4 id)])
              (if (void? result)
                  (display-result "Account deleted successfully!")
                  (display-result result)))
            (display-result "Invalid ID!")))])

; Search for an account
(new button%
     [parent frame]
     [label "Search by ID"]
     [callback
      (λ (button event)
        (define id
          (string->number (send id-field get-value)))

        (if (number? id)
            (display-result (f5 id))
            (display-result "Invalid ID!")))])

; show time
(send frame show #t)
















