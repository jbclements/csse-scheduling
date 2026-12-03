#lang typed/racket

;; this file checks that the instructors don't have more units
;; scheduled than they have available

(require "read-schedule.rkt"
         ;"scheduled-by-csse-dept.rkt"
         ;"types.rkt"
         "qtr-math.rkt")

(provide qtr-spare-capacity-check
         sem-spare-capacity-check
         qtr-availability->total-wtus
         sem-availability->total-wtus
         AvailSexp
         AssignedSexp)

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
;; an WTUDist represents the wtus that this instructor
;; has available; it can either be a pooled number of total wtu, or
;; a split number of WTUs. 
(define-type WTUDist (U YearWTUs SemWTUs QtrWTUs UnkWTUs))
(struct YearWTUs ([total : Real]) #:transparent)
(struct SemWTUs ([fall : Real] [spring : Real]) #:transparent)
(struct QtrWTUs ([fall : Real] [winter : Real] [spring : Real]) #:transparent)
;; not our instructors, no data on their availability:
(struct UnkWTUs () #:transparent)

(define-type NNER Nonnegative-Exact-Rational)
(define-predicate nner? NNER)

(define (qtr-spare-capacity-check [qtr : CPTN]
                              [scheduled : (Listof InstructorA)]
                              [availability : (Listof (List Symbol AvailSexp))]
                              [assigned-time : (Listof (List Symbol AssignedSexp))])
  (when (not (equal? assigned-time '()))
    (error 'qtr-spare-capacity-check "unimplemented: assigned time for qtrs"))
  ((inst spare-capacity-check/helper InstructorA)
   qtr scheduled car qtr-instructor-availability availability '()))

;; this one is for semesters
(define (sem-spare-capacity-check [qtr : CPTN]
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
  (define total-wtus
    (wtudist->total-wtus (avail-sexp->wtudist availability)))
  (list name
        (round-to-hundredth spare-wtus)
        (round-to-hundredth total-wtus)))

;; given a name, a schedule, a catalog cycle, and an availability, return
;; the number of unassigned WTUs for the *year*; along the way, though,
;; check that there are no violations by quarter.
(define (semester-instructor-availability
         [name : Symbol] [schedule : InstructorSA] [this-cycle : CatalogCycle]
         [base-availability : AvailSexp]
         [assigned-time : AssignedSexp])
  : (List Symbol Real Real)
  (define (check-some-terms [terms : (Listof (U 'f 's))] [wtus : Real])
    (check-wtus this-cycle name schedule terms wtus))
  (define availability (subtract-wtudist
                        (avail-sexp->wtudist base-availability)
                        (assigned-time-sexp->wtudist assigned-time)))
  (define spare-wtus
    (match availability
      [(YearWTUs wtus) (check-some-terms '(f s) wtus)]
      [(SemWTUs fall-wtus spring-wtus)
       (+ (check-some-terms '(f) fall-wtus)
          (check-some-terms '(s) spring-wtus))]
      [(UnkWTUs) 0]))
  (define total-wtus (wtudist->total-wtus availability))
  (list name
        (round-to-hundredth spare-wtus)
        (round-to-hundredth total-wtus)))

;; given an availability sexp and an assigned-time sexp, return the total
;; number of available WTUs for the year
(define (sem-availability->total-wtus [availability : AvailSexp]
                                      [assigned-time : AssignedSexp])
  (wtudist->total-wtus (subtract-wtudist
                        (avail-sexp->wtudist availability)
                        (assigned-time-sexp->wtudist assigned-time))))

(define (qtr-availability->total-wtus [availability : AvailSexp]) : Real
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
;; then return spare wtus. can be negative.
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
      (printf "instructor ~v has ~a > ~a wtus for quarters ~v\n"
              name (~r wtu-sum #:precision 2) (~r limit #:precision 2) year-seasons))
    (- limit wtu-sum))

(define (round-to-hundredth [n : Real]) : Real
  (/ (round (* n 100)) 100))

;; map the sexp spec of availability to an wtudist
(define (avail-sexp->wtudist [availability : AvailSexp]) : WTUDist
  (match availability
    ['tt-standard  (YearWTUs tt-sem-standard-wtus)]
    ['tt-first-year (YearWTUs tt-sem-first-year-wtus)]
    ['tt-second-year (YearWTUs  tt-sem-second-year-wtus)]
    ['lec-standard (YearWTUs lec-sem-standard-wtus)]
    ['absent (YearWTUs absent-wtus)]
    [(list 'total (? real? wtus)) (YearWTUs wtus)]
    [(list (list 'f (? real? fall-wtus))
           (list 's (? real? spring-wtus)))
     (SemWTUs fall-wtus spring-wtus)]
    ;; perform no checks, return zero.
    ['not-ours (YearWTUs 0)]
    [other (error 'avail-sexp->wtudist "unrecognized availability format (1): ~e" other)]))

(define (qtr-avail-sexp->wtudist [availability : AvailSexp]) : WTUDist
  (match availability
    ['tt-standard  (YearWTUs tt-qtr-standard-wtus)]
    ['tt-first-year (YearWTUs tt-qtr-first-year-wtus)]
    ['tt-second-year (YearWTUs  tt-qtr-second-year-wtus)]
    ['lec-standard (YearWTUs lec-qtr-standard-wtus)]
    ['absent (YearWTUs absent-wtus)]
    [(list 'total (? nner? wtus)) (YearWTUs wtus)]
    [(list (list 'f (? real? fall-wtus))
           (list 'w (? real? winter-wtus))
           (list 's (? real? spring-wtus)))
     (QtrWTUs fall-wtus winter-wtus spring-wtus)]
    ;; perform no checks, return zero.
    ['not-ours (YearWTUs 0)]
    [other (error 'avail-sexp->wtudist "unrecognized availability format (1): ~e" other)]))


;; map the sexp spec of assigned-time to an wtudist. return a SemWTUs if possible
;; (makes subtraction work for all kinds of availability).
(define (assigned-time-sexp->wtudist [assigned-time : AssignedSexp]) : WTUDist
  (match assigned-time
    [(list 'total 0) (SemWTUs 0 0)]
    [(list 'total (? real? r)) (YearWTUs r)]
    [(list (list 'f (? real? f))
           (list 's (? real? s)))
     (SemWTUs f s)]
    ['no-data (SemWTUs 0 0)]))


(define (nonneg-check [x : Real]) : Real
  (cond [(< x 0)
         (error 'pos-check "number was expected to be nonnegative: ~e" x)]
        [else x]))

;; subtract assigned-time from availability... but actually, just
;; subtract one wtudist from another
(define (subtract-wtudist [availability : WTUDist] [assigned-time : WTUDist]) : WTUDist
  (match* (availability assigned-time)
    [((UnkWTUs) _) (UnkWTUs)]
    [((YearWTUs a1) (YearWTUs b1))
     (YearWTUs (nonneg-check (- a1 b1)))]
    [((YearWTUs a1) (SemWTUs b1 b2))
     (YearWTUs (nonneg-check (- a1 (+ b1 b2))))]
    [((SemWTUs a1 a2) (SemWTUs b1 b2))
     (SemWTUs (nonneg-check (- a1 b1)) (nonneg-check (- a2 b2)))]
    [(other1 other2)
     (error 'subtract-availability "can't subtract yearly wtu dist ~e from split wtu dist ~e"
            assigned-time availability)]))

;; given a wtu distribution representing wtu availability, return
;; the sum. NB for uses of this function, it makes sense to return
;; availability zero for UnkWTUs
(define (wtudist->total-wtus [availability : WTUDist]) : Real
  (match availability
    [(UnkWTUs) 0]
    [(YearWTUs wtus) wtus]
    [(SemWTUs f s) (+ f s)]
    [(QtrWTUs f w s) (+ f w s)]))

(module+ test
  (require typed/rackunit)
  (check-equal? (qtr-availability->total-wtus 'lec-standard) 45)
  (check-equal? (sem-availability->total-wtus 'lec-standard 'no-data) 30)
  (check-equal? (qtr-availability->total-wtus '(fall-winter 3.3)) 3.3)
  (check-equal? (qtr-availability->total-wtus '((f 10) (w 2) (s 9))) 21)
  (check-equal? (sem-availability->total-wtus '((f 10) (s 9)) 'no-data) 19)
  
  (check-equal? (qtr-availability->total-wtus '(total 30)) 30)
  (check-equal? (sem-availability->total-wtus '(total 30) 'no-data) 30)

  (check-equal? (sem-availability->total-wtus 'tt-standard '(total 11)) #e7.5)
  
  (check-equal? (check-wtus (ann "2026-2028" CatalogCycle)
                            'gonzo
                            '(gonzo (f csc3300) (s csc2001 csc2001L csc3300))
                            '(f s)
                            20)
                #e8.4)
  
  (check-equal? (semester-instructor-availability
                 'gonzo
                 '(gonzo (f csc3300) (s csc2001 csc2001L csc3300))
                 "2026-2028"
                 'tt-standard
                 '(total 3.3))
                (list 'gonzo 3.6 (- 18.5 3.3)))

  (check-exn
   #px"can't subtract"
   (λ () (semester-instructor-availability
                 'gonzo
                 '(gonzo (f csc3300) (s csc2001 csc2001L csc3300))
                 "2026-2028"
                 '((f 10) (s 4))
                 '(total 3.3))))

  ;; should print message "instructor 'gonzo has ...
  (check-equal?
   (semester-instructor-availability
    'gonzo
    '(gonzo (f csc3300) (s csc2001 csc2001L csc3300))
    "2026-2028"
    '((f 10) (s 4))
    '((f 3) (s 0)))
   (list 'gonzo (+ (- #e7 #e3.3) (- #e4 #e8.3)) 11))


  )