#lang typed/racket

;; this file checks that the instructors don't have more units
;; scheduled than they have available

(require "read-schedule.rkt"
         ;"scheduled-by-csse-dept.rkt"
         ;"types.rkt"
         "qtr-math.rkt")

(provide spare-capacity-check
         semester-spare-capacity-check
         availability->total-wtus)

(define-type AvailSexp
  (U 'tt-standard
     'tt-first-year
     'tt-second-year
     'lec-standard
     'absent
     (List 'total Real)
     (List (List 'f Real) (List 'w Real) (List 's Real))
     (List (List 'f Real) (List 's Real))
     (List 'fall-winter Real)
     (List 'fall-spring Real)
     (List 'winter-spring Real)))

;; introduced after the change to semesters:
(define-type AssignedSexp
  (U 'no-data
     (List 'total Real)
     (List (List 'f Real) (List 's Real))))

;; make sure the two are the same, then return either one of them
(define (=Z [a : Real] [b : Real]) : Real
  (unless (equal? a b)
    (error '=Z "these two were supposed to be equal: ~e and ~e"
           a b))
  b)

;; the contract
(define full-time-wtus-per-term 15)

;; tt reductions
(define tt-service-wtus-per-term      3)
(define tt-qtr-advising-wtus-per-term 2)
(define tt-qtr-standard-wtus-per-term (=Z (max 0
                                               (- full-time-wtus-per-term
                                                  tt-service-wtus-per-term
                                                  tt-qtr-advising-wtus-per-term))
                                          10))

;; qtrs
(define qtrs-per-year 3)

(define lec-qtr-standard-wtus (=Z (* qtrs-per-year full-time-wtus-per-term)
                                  45))
(define tt-qtr-standard-wtus  (=Z (* qtrs-per-year tt-qtr-standard-wtus-per-term)
                                  30))
(define tt-qtr-first-year-wtus 20)
(define tt-qtr-second-year-wtus 20)

(define absent-wtus 0)

;; semesters

(define semesters-per-year 2)

;; proposed 3-wtu reduction for research
(define tt-scholarship-wtu-reduction 3) ;; per year, not per term
(define tt-sem-advising-wtus-per-term #e1.25)
(define tt-sem-cfa-course-release 3)

(define lec-sem-standard-wtus (=Z (* semesters-per-year full-time-wtus-per-term)
                                  30))
(define tt-sem-standard-wtus (=Z (max
                                  0
                                  (- (* semesters-per-year
                                        (- full-time-wtus-per-term
                                           tt-service-wtus-per-term
                                           tt-sem-advising-wtus-per-term))
                                     tt-scholarship-wtu-reduction))
                                 #e18.5))

(define tt-sem-first-year-wtus (=Z (* semesters-per-year
                                      (max 0
                                           (- full-time-wtus-per-term
                                              tt-service-wtus-per-term
                                              tt-sem-advising-wtus-per-term
                                              tt-sem-cfa-course-release)))
                                   #e15.5))
(define tt-sem-second-year-wtus tt-sem-first-year-wtus)

;; only doing this for semesters...
;; an availrec represents the wtus that this instructor
;; has available; it can either be a pooled number of total wtu, or
;; a split number of WTUs. 
(define-type AvailRec (U TotalAvail SplitAvail))
(struct TotalAvail ([total : Real]) #:transparent)
(struct SplitAvail ([fall : Real] [spring : Real]) #:transparent)

(define-type NNER Nonnegative-Exact-Rational)
(define-predicate nner? NNER)

;; this is for quarters... Don't want to deal with renaming.
(define (spare-capacity-check [qtr : CPTN]
                              [scheduled : (Listof InstructorA)]
                              [availability : (Listof (List Symbol AvailSexp))])
  ((inst spare-capacity-check/helper InstructorA)
   qtr scheduled car qtr-instructor-availability availability '()))

;; this one is for semesters
(define (semester-spare-capacity-check [qtr : CPTN]
                                       [scheduled : (Listof InstructorSA)]
                              [availability : (Listof (List Symbol AvailSexp))]
                              [assigned-time : (Listof (List Symbol AssignedSexp))])
  ((inst spare-capacity-check/helper InstructorSA)
   qtr scheduled car semester-instructor-availability availability assigned-time))

;; given a schedule and availability, provide warnings about
;; mismatches between the lists of instructors, then provide
;; warnings about instructors that are over their specified
;; availabilities, then return an association list from instructor
;; to spare wtus and total wtus

(: spare-capacity-check/helper
   (All (IType) (CPTN (Listof IType) (IType -> Symbol)
                      (Symbol IType CatalogCycle AvailSexp AssignedSexp -> (List Symbol Real Real))
                      (Listof (List Symbol AvailSexp))
                      (Listof (List Symbol AssignedSexp))
                      -> (Listof (List Symbol Real Real)))))
(define (spare-capacity-check/helper qtr scheduled instructor-name instructor-check availability assigned-time)
  : (Listof (List Symbol Real Real))

  (define this-cycle (qtr->catalog-cycle qtr))
  ;; names from schedule
  (define scheduled-names (map instructor-name scheduled))
  ;; names from availability
  (define available-names (map (inst first Symbol) availability))
  
  (define without-availability
    (set-subtract scheduled-names available-names))
  (when (not (empty? without-availability))
    (printf
     "These instructors have schedules but no listed availability:\n")
    (pretty-display without-availability))

  (define without-schedules
    (set-subtract available-names scheduled-names))
  (when (not (empty? without-schedules))
    (printf
     "These instructors have availability but no listed schedules:\n")
    (pretty-display without-schedules))

  ;; these instructors appear in both lists:
  (define instructors (set-intersect scheduled-names available-names))

  (for/list : (Listof (List Symbol Real Real))
    ([name (in-list instructors)])
    (define irec : IType
      (or (findf (λ ([i : IType]) (equal? (instructor-name i) name)) scheduled)
          (error 'spare-capacity "internal-error 99942")))
    (define i-availability
      (or (findf (λ ([i : (List Symbol AvailSexp)]) (equal? (first i) name)) availability)
          (error 'spare-capacity "internal error 17192873")))
    (define i-assigned
      (or (findf (λ ([i : (List Symbol AssignedSexp)]) (equal? (first i) name)) assigned-time)
          (list name 'no-data)))
    ;; cast can't fail by earlier intersection check:
    (instructor-check name
                      irec
                      this-cycle
                      (second i-availability)
                      (second i-assigned))))

(define (qtr-instructor-availability [name : Symbol] [schedule : InstructorA]
                                 [this-cycle : CatalogCycle]
                                 [availability : AvailSexp]
                                 [assigned-time : AssignedSexp])
  : (List Symbol Real Real)
  (unless (equal? assigned-time 'no-data)
    (error 'qtr-instructor-availability
           "this function can't handle assigned time, sorry..."))
  (define checky (λ ([qtrs : (Listof (U 'f 'w 's))]
                     [wtus : Real])
                   (check-wtus this-cycle name schedule qtrs wtus)))
  (define spare-wtus
    ;; cast must succeed by earlier intersection check:
    (match availability
      ['tt-standard (checky '(f w s) tt-qtr-standard-wtus)]
      ['tt-first-year (checky '(f w s) tt-qtr-first-year-wtus)]
      ['tt-second-year (checky '(f w s) tt-qtr-second-year-wtus)]
      ['lec-standard (checky '(f w s) lec-qtr-standard-wtus)]
      ['absent (checky '(f w s) absent-wtus)]
      [(list 'total (? real? wtus)) (checky '(f w s) wtus)]
      [(list (list 'f (? real? fall-wtus))
             (list 'w (? real? winter-wtus))
             (list 's (? real? spring-wtus)))
       (+ (checky '(f) fall-wtus)
          (checky '(w) winter-wtus)
          (checky '(s) spring-wtus))]
      [(list 'fall-winter (? real? wtus))
       (+ (checky '(f w) wtus)
          (checky '(s) 0))]
      [(list 'winter-spring (? real? wtus))
       (+ (checky '(f) 0)
          (checky '(w s) wtus))]
      [(list 'fall-spring (? real? wtus))
       (+ (checky '(w) 0)
          (checky '(f s) wtus))]
      ;; perform no checks, return zero.
      ['not-ours 0]
      [other (error 'spare-wtus "unrecognized availability format (1): ~e" other)]))
  (define total-wtus (availability->total-wtus
                      availability))
  (list name
        (round-to-hundredth spare-wtus)
        (round-to-hundredth total-wtus)))

;; given a name, a schedule, a catalog cycle, and an availability, return
;; the number of unassigned WTUs for the *year*; along the way, though,
;; check that there are no violations by quarter.
(define (semester-instructor-availability
         [name : Symbol] [schedule : InstructorSA] [this-cycle : CatalogCycle]
         [base-availability : AvailSexp]
         ;; unused, so far.
         [assigned-time : AssignedSexp])
  : (List Symbol Real Real)
  (define (check-some-terms [terms : (Listof (U 'f 's))] [wtus : Real])
    (check-wtus this-cycle name schedule terms wtus))
  (define availability (subtract-availability
                        (avail-sexp->availrec base-availability)
                        (assigned-time-sexp->availrec assigned-time)))
  (define spare-wtus
    ;; cast must succeed by earlier intersection check:
    (match availability
      ['tt-standard (check-some-terms '(f s) tt-sem-standard-wtus)]
      ['tt-first-year (check-some-terms '(f s) tt-sem-first-year-wtus)]
      ['tt-second-year (check-some-terms '(f s) tt-sem-second-year-wtus)]
      ['lec-standard (check-some-terms '(f s) lec-sem-standard-wtus)]
      ['absent (check-some-terms '(f s) absent-wtus)]
      [(list 'total (? real? wtus)) (check-some-terms '(f s) wtus)]
      [(list (list 'f (? real? fall-wtus))
             (list 's (? real? spring-wtus)))
       (+ (check-some-terms '(f) fall-wtus)
          (check-some-terms '(s) spring-wtus))]
      ;; perform no checks, return zero.
      ['not-ours 0]
      [other (error 'semester-spare-wtus "unrecognized availability format (1): ~e" other)]))
  (define total-wtus (availability->total-wtus
                      availability
                      #:sem #t))
  (list name
        (round-to-hundredth spare-wtus)
        (round-to-hundredth total-wtus)))

(define (availability->total-wtus [availability : AvailSexp] [assigned-time : AssignedSexp 'no-data] #:sem [semester? #f])
  (cond [semester?
         (define availrec (avail-sexp->availrec availability))
         (match availrec
           [(TotalAvail n) n]
           [(SplitAvail f s) (+ f s)])]
        [else (qtr-availability->total-wtus availability assigned-time)]))

(define (qtr-availability->total-wtus [availability : AvailSexp] [assigned-time : AssignedSexp]) : Real
  (unless (equal? assigned-time 'no-data)
    (error 'qtr-availability->total-wtus
           ;; should only be called on quarters, with assigned-time missing....
           "refactor fail, shouldn't get here with assigned time."))
  (match availability
    ['tt-standard tt-qtr-standard-wtus]
    ['tt-first-year tt-qtr-first-year-wtus]
    ['tt-second-year tt-qtr-second-year-wtus]
    ['lec-standard lec-qtr-standard-wtus]
    ['absent absent-wtus]
    [(list 'total (? real? wtus)) wtus]
    [(list (list 'f (? real? fall-wtus))
           (list 'w (? real? winter-wtus))
           (list 's (? real? spring-wtus)))
     (+ fall-wtus
        winter-wtus
        spring-wtus)]
    [(list (list 'f (? real? fall-wtus))
           (list 's (? real? spring-wtus)))
     (error 'availability->total-wtus
            "quarter availability should include winter availability")]
    [(list (or 'fall-winter 'fall-spring 'winter-spring) (? real? wtus))
     wtus]
    ;; perform no checks, return zero.
    ['not-ours 0]
    [other (error 'spare-wtus "unrecognized availability format (2): ~e" other)]))




;; given a catalog cycle, a name (used for error printout), a schedule,
;; a list of seasons of interest, and a WTU limit, print a message if the 
;; sum of the scheduled wtus are > than the limit,
;; then return spare wtus
(define (check-wtus [this-cycle : CatalogCycle]
                    [name : Symbol] [schedule : (U InstructorSA InstructorA)]
                    [year-seasons : (Listof (U 'f 'w 's))]
                    [limit : Real])
    (define wtu-sum
      (apply
       +
       (map (λ ([c : Assignment]) (assignment-wtus this-cycle c))
            (apply (inst append Assignment)
                   (for/list : (Listof (Listof Assignment))
                     ([t (in-list year-seasons)])
                     ;; cast should succeed because q in '(f w s)
                     (cdr (cast (assoc t (cdr schedule))
                                (Pairof Symbol QuarterA))))))))
    (when (< (+ limit 1e-5) wtu-sum)
      (printf "instructor ~v has ~v > ~v wtus for quarters ~v\n"
              name wtu-sum limit year-seasons))
    (- limit wtu-sum))


(define (round-to-hundredth [n : Real]) : Real
  (/ (round (* n 100)) 100))

;; map the sexp spec of availability to an availrec
(define (avail-sexp->availrec [availability : AvailSexp]) : AvailRec
  (match availability
    ['tt-standard  (TotalAvail tt-sem-standard-wtus)]
    ['tt-first-year (TotalAvail tt-sem-first-year-wtus)]
    ['tt-second-year (TotalAvail  tt-sem-second-year-wtus)]
    ['lec-standard (TotalAvail lec-sem-standard-wtus)]
    ['absent (TotalAvail absent-wtus)]
    [(list 'total (? nner? wtus)) (TotalAvail wtus)]
    [(list (list 'f (? nner? fall-wtus))
           (list 's (? nner? spring-wtus)))
     (SplitAvail fall-wtus spring-wtus)]
    ;; perform no checks, return zero.
    ['not-ours (TotalAvail 0)]
    [other (error 'avail-sexp->availrec "unrecognized availability format (1): ~e" other)]))


;; map the sexp spec of assigned-time to an availrec. return a split-avail if possible
;; (makes subtraction work for all kinds of availability).
(define (assigned-time-sexp->availrec [assigned-time : AssignedSexp]) : AvailRec
  (match assigned-time
    [(list 'total 0) (SplitAvail 0 0)]
    [(list 'total (? nner? r)) (TotalAvail r)]
    ['no-data (SplitAvail 0 0)]))


(define (nonneg-check [x : Real]) : Real
  (cond [(< x 0)
         (error 'pos-check "number was expected to be nonnegative: ~e" x)]
        [else x]))

(define (subtract-availability [availability : AvailRec] [assigned-time : AvailRec])
  (match* (availability assigned-time)
    [((TotalAvail a1) (TotalAvail b1))
     (TotalAvail (nonneg-check (- a1 b1)))]
    [((TotalAvail a1) (SplitAvail b1 b2))
     (TotalAvail (nonneg-check (- a1 (+ b1 b2))))]
    [((SplitAvail a1 a2) (SplitAvail b1 b2))
     (SplitAvail (nonneg-check (- a1 b1)) (nonneg-check (- a2 b2)))]
    [(other1 other2)
     (error 'subtract-availability "can't subtract total availability ~e from split availability ~e"
            assigned-time availability)]))

(module+ test
  (require typed/rackunit)
  (check-equal? (qtr-availability->total-wtus 'lec-standard 'no-data) 45)
  (check-equal? (availability->total-wtus 'lec-standard 'no-data #:sem #t) 30)
  (check-equal? (qtr-availability->total-wtus '(fall-winter 3.3) 'no-data) 3.3)
  (check-equal? (qtr-availability->total-wtus '((f 10) (w 2) (s 9)) 'no-data) 21)
  (check-equal? (availability->total-wtus '((f 10) (s 9)) 'no-data #:sem #t) 19)
  
  (check-equal? (qtr-availability->total-wtus '(total 30) 'no-data) 30)
  (check-equal? (availability->total-wtus '(total 30) 'no-data #:sem #t) 30))