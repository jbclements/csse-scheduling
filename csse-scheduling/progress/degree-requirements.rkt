#lang typed/racket/base

;; this file contains information related to student requirements
;; for graduation

(require "../canonicalize.rkt"
         "../course-listings.rkt"
         "../types.rkt"
         "../group-courses.rkt"
         racket/list
         racket/match
         racket/format)

(provide Requirement
         ReqFun
         program-requirements
         pass-requirement
         pass-with-c-requirement
         pass-in-qtr-requirement
         pass-with-c-in-qtr-requirement
         took-in-qtr-requirement
         missing-requirements

         passed-data-structures?
         passed-bigger-projects?

         passing-grade?
         c-passing-grade?

         course-group-names)

;; in these catalogs, certain old courses should count for technical electives
(define q2s-catalogs : (Listof CatalogCycle)
  '("2026-2028"))

;; given a list of grades, a course id, and a predicate mapping a grade to
;; a boolean, return a list of lists of grade-records indicating the
;; ways that the requirement could be satisfied.
(define (passed-pred [course-id : Course-Id]
                     [pred : (Grade -> Boolean)]) : ReqFun
  (check-course course-id)
  (define passed-course?
    (λ ([gr : Grade-Record])
      (and (equal? (second gr)
                   course-id)
           (pred (gr-grade gr)))))
  (satisfied-pred passed-course?))

;; given a list of grades, and a predicate indicating whether a
;; Grade-Record satisfies the requirement, return a list of
;; lists of grade-recrods indicating the ways that the requirement
;; could be satisfied
(define (satisfied-pred [pred : (Grade-Record -> Boolean)]) : ReqFun
  (λ ([student-grades : (Listof Grade-Record)])
    (define satisfying-rows
      (filter pred student-grades))
    (for/list ([row (in-list satisfying-rows)])
      (remove row student-grades))))

;; is this a canonical course id?
(define (check-course [course-id : String]) : Void
  (unless (canonical-id? course-id)
    (raise-argument-error 'check-course
                          "canonical course id"
                          0 course-id))
  (void))

(define c-passing-grades : (Listof String)
  '("A" "A-" "B+" "B" "B-" "C+" "C" "C-"))

(define passing-grades : (Listof String)
  '("A" "A-" "B+" "B" "B-" "C+" "C" "C-" "D+" "D" "D-" "CR"))

(define (grade-names->pred [grade-names : (Listof Grade)]) :
  (Grade -> Boolean)
  (λ ([g : Grade]) (not (not (member g grade-names)))))

(define passing-grade?
  (grade-names->pred passing-grades))

(define c-passing-grade?
  (grade-names->pred c-passing-grades))

(define (any-grade? [g : Grade]) : Boolean
  #t)

;; Requirements are interesting; for most requirements, students
;; cannot fulfill multiple requirements using the same course.
;; accordingly, determining whether a collection of requirements
;; is met requires "assigning" grades to certain requirements. To
;; model this, requirements accept a list of grades and return
;; a list of possible ways in which the requirement is satisfied,
;; where a "way" is represented as a list of the course grades not
;; yet "used" by the requirement.

;; a ReqFun represents a requirement test; it accepts a list of
;; grades, and returns a list of lists of grade-records,
;; indicating the ways in which that requirement could "use up"
;; the student's grades. The empty list therefore indicates failure.

;; Unsurprisingly, this leads to some pretty catastrophic exponential
;; blow-up. Accordingly, we use the or!/req function which cuts off
;; exploration at the first success. I believe this is a reasonable
;; analog of prolog's "cut" operator.

;; FIXME: should probably make catalog-cycle an argument to reqfun...
(define-type ReqFun ((Listof Grade-Record) -> (Listof (Listof Grade-Record))))
;; FIXME: punting harder on this...
(define-type CCReqFun (CatalogCycle -> ReqFun))

(define-type Requirement (List ReqName ReqFun))

(define impossible/req : ReqFun (λ (g) '()))

;; time for some combinators:

;; given a course id,
;; did the student pass the given course with a grade of C- or better?
(define (passc/req [course-id : Course-Id]) : ReqFun
  (passed-pred course-id c-passing-grade?))

;; given a course id,
;; did the student pass the given course at all?
(define (pass/req [course-id : Course-Id]) : ReqFun
  (passed-pred course-id passing-grade?))

;; given a course id, did the student take the class
;; (not necessarily finished, but definitely qualified for)
(define (took/req [course-id : Course-Id]) : ReqFun
  (passed-pred course-id any-grade?))

(define (pass-with-grade-in-qtr/req [course-id : Course-Id] [qtr : Qtr]
                                    [grade-pred : (Grade -> Boolean)]) : ReqFun
  (check-course course-id)
  (satisfied-pred (λ ([gr : Grade-Record])
                    (and (= (gr-qtr gr) qtr)
                         (equal? (gr-course gr) course-id)
                         (grade-pred (gr-grade gr))))))

(define (pass-in-qtr/req [course-id : Course-Id] [qtr : Qtr]) : ReqFun
  (pass-with-grade-in-qtr/req course-id qtr passing-grade?))

(define (pass/c-in-qtr/req [course-id : Course-Id] [qtr : Qtr]) : ReqFun
  (pass-with-grade-in-qtr/req course-id qtr c-passing-grade?))

;; given a course id, did the student take the course?
(define (took-in-qtr/req [course-id : Course-Id] [qtr : Qtr]) : ReqFun
  (pass-with-grade-in-qtr/req course-id qtr (λ (x) #t)))

;; combine two requirement-funs with an 'or'
(define (or/req [rf1 : ReqFun] [rf2 : ReqFun])
  (λ ([g : (Listof Grade-Record)])
    (remove-duplicates (append (rf1 g) (rf2 g)))))

;; short-cutting or; used to control exponential explosion.
;; use only when the first possible hit is always okay.
(define (or!/req [rf1 : ReqFun] [rf2 : ReqFun]) : ReqFun
  (λ ([g : (Listof Grade-Record)])
    (define ways1 (rf1 g))
    (cond [(empty? ways1)
           (rf2 g)]
          [else ways1])))

;; common abstraction: one of these courses, pick the first one that
;; matches, must pass
(define (or!/reqlist/pass [courses : (Listof Course-Id)]) : ReqFun
  (cond [(null? courses)
         (error 'or!/reqlist/pass "don't call with empty list")]
        [(null? (rest courses))
         (pass/req (first courses))]
        [else
         (or!/req (pass/req (first courses))
                  (or!/reqlist/pass (rest courses)))]))

;; combine two requirement-funs with an 'and, assuming
;; the requirements must be satisfied by different course sets
(define (and/req [rf1 : ReqFun] [rf2 : ReqFun]) : ReqFun
  (λ ([g : (Listof Grade-Record)])
    (define ways1 (rf1 g))
    (remove-duplicates
     (apply
      append
      (for/list : (Listof (Listof (Listof Grade-Record)))
        ([way (in-list ways1)])
        (rf2 way))))))


;; given a list of courses, return the first success.
;; eliminates lots of garbage collection
(define (passed-one-of/req [courses : (Listof Course-Id)]) : ReqFun
  (cond [(empty? courses) impossible/req]
        [else (or!/req (pass/req (first courses))
                       (passed-one-of/req (rest courses)))]))

(define (took-one-of/req [courses : (Listof Course-Id)]) : ReqFun
  (cond [(empty? courses) impossible/req]
        [else (or!/req (took/req (first courses))
                       (took-one-of/req (rest courses)))]))

;; make a "ghost" requirement that checks the requirement but
;; does not deduct the used courses from the list of grades available.
;; useful as e.g. when passing 102 is used as evidence that student
;; has 101 credit
;; WHOA... I see now that this design makes everything much more order-sensitive;
;; if you check the later course first, then the ghost-req won't see it. A better
;; solution would be to allow the ghost/req to see the full list of courses taken.
;; unfortunately, I think that requires changing the type of reqfun, and would
;; probably be a lot of work. Are there other bad uses of ghost/req hiding out
;; there besides 225/357?
(define (ghost/req [rf : ReqFun]) : ReqFun
  (λ ([g : (Listof Grade-Record)])
    (cond [(not (empty? (rf g))) (list g)]
          [else '()])))

;; has the student passed the "bigger projects"/OO course?
(define passed-bigger-projects? : ReqFun
  (or!/req
   (or!/req (passc/req "csc102")
            (passc/req "csc203"))
   (ghost/req (took/req "csc357"))))

;; has the student passed the data structures course?
(define passed-data-structures? : ReqFun
  (or!/req
   (or!/req (passc/req "csc103")
            (passc/req "csc202"))
   (ghost/req (took/req "csc357"))))

;; passed-101 : has the student passed 101 or taken a later course
;; indicating that they didn't need it?
(define passed-101?
  (or!/req (passc/req "csc101")
           (ghost/req
            (took-one-of/req '("csc102" "csc103" "csc202" "csc203" "csc357")))))

(define passed-csc1000?
  (or!/req (pass/req "csc1000")
           (or!/req (pass/req "cpe100")
                    (ghost/req (pass/req "csc123")))))

(define passed-csc1001?
  (or!/req (passc/req "csc1001")
           (or!/req
            passed-101?
            (ghost/req
             (took-one-of/req '("csc2001"
                                "cpe133"))))))

(define passed-csc1024?
  (or!/reqlist/pass '("csc1024" "csc123")))

(define passed-csc2001?
  (or!/reqlist/pass '("csc2001" "csc202")))

(define passed-225?
  (or!/req (pass/req "csc225")
           (ghost/req
            (took/req "csc357"))))

(define passed-cpe2300?
  (or!/reqlist/pass '("cpe2300" "csc225" "cpe233")))

(define passed-cpe2301?
  (or!/reqlist/pass '("cpe2301" "cpe133")))

(define passed-csc2050?
  (or!/reqlist/pass '("csc2050" "csc357")))

(define passed-csc3001?
  ;; could eat the 464 req. for cpes... but cpes don't need 3001.
  (or!/reqlist/pass '("csc3001" "csc364" "cpe464")))

(define passed-csc3100?
  (or!/req (pass/req "csc3100")
           (or!/req (and/req (pass/req "csc308")
                             (pass/req "csc309"))
                    (pass/req "csc307"))))

(define passed-csc3300?
  (or!/reqlist/pass '("csc3300" "csc430")))

(define passed-cpe3300?
  (or!/reqlist/pass '("cpe3300" "cpe333" "cpe315")))

(define passed-csc3449?
  (or!/reqlist/pass '("csc3449" "csc349")))

(define passed-cpe3160?
  (or!/reqlist/pass '("cpe3160" "cpe329" "cpe316")))



(define passed-csc3201?
  (or!/reqlist/pass '("csc3201" "csc321" "csc422" "cpe426" "csc323" "csc325")))

(define passed-csc4160?
  (or!/req (pass/req "csc4160")
           (and/req (pass/req "csc402")
                    (pass/req "csc405"))))

(define passed-csc4161? (or!/reqlist/pass '("csc4161" "csc406")))

(define passed-csc4553? (or!/reqlist/pass '("csc4553" "csc453")))

(define passed-cpe4464? (or!/reqlist/pass '("cpe4464" "cpe464")))

(define passed-ee2211?
  (or!/req (pass/req "ee2211")
           (and/req (pass/req "ee115")
                    (pass/req "ee215"))))

(define passed-ee2212? (or!/reqlist/pass '("ee2212" "ee212")))

(define passed-ee2241?
  (or!/req (pass/req "ee2241")
           (and/req (pass/req "ee145")
                    (pass/req "ee245"))))

(define passed-ee2328?
  (or!/req (pass/req "ee2328")
           (and/req (pass/req "ee228")
                    (and/req (pass/req "cpe328")
                             (pass/req "cpe368")))))

(define passed-ee3302?
  (or!/req (pass/req "ee3302")
           (and/req (pass/req "ee302")
                    (pass/req "ee342"))))

(define passed-ee3306?
  (or!/req (pass/req "ee3306")
           (and/req (and/req (pass/req "ee306")
                             (pass/req "ee346"))
                    (and/req (pass/req "ee307")
                             (pass/req "ee347")))))

(define passed-ee3308?
  (or!/req (pass/req "ee3308")
           (and/req (pass/req "ee308")
                    (pass/req "ee348"))))

(define passed-ee3255?
  (or!/req (pass/req "ee3255")
           (and/req (pass/req "ee255")
                    (pass/req "ee295"))))

(define passed-ee3335?
  (or!/req (pass/req "ee3335")
           (and/req (pass/req "ee335")
                    (pass/req "ee375"))))

(define passed-ee3329?
  (or!/reqlist/pass '("ee3329" "cpe329" "cpe336")))

(define passed-ee4314?
  (or!/reqlist/pass '("ee4314" "ee314")))

(define passed-ee4461?
  (or!/req (pass/req "ee4461")
           (and/req (pass/req "ee460")
                    (pass/req "ee461"))))

(define passed-ee4462?
  (or!/reqlist/pass '("ee4462" "ee462")))

(define ee-passed-101?
  (or!/req (pass/req "csc101")
           (ghost/req
            (took-one-of/req '("cpe133" "csc202" "csc203" "csc102" "csc103")))))

(define passed-ee111?
  (or!/req (pass/req "ee111")
           (ghost/req (took/req "ee212"))))

(define passed-ee1111?
  (or!/req (pass/req "ee1111")
           passed-ee111?))

(define passed-ee151?
  (or!/req (pass/req "ee151")
           (ghost/req (took/req "ee212"))))

(define ee-passed-211?
  (or!/req (pass/req "ee211")
           (ghost/req
            (took/req "ee212"))))

(define ee-passed-241?
  (or!/req (pass/req "ee241")
           (ghost/req
            (took/req "ee212"))))

(define passed-circuits?
  (or!/req (pass/req "ee112")
           (or!/req
            (pass/req "ee113")
            (ghost/req
             (took-one-of/req '("ee211" "ee212"))))))

(define passed-circuits-lab?
  (or!/req (passed-one-of/req '("ee143" "ime156"))
           (ghost/req
            (took-one-of/req '("ee211" "ee212")))))

(define passed-cpe-circuits-lab?
  (or!/req (passed-one-of/req '("ee143" "ime156" "cpe488"))
           (ghost/req
            (took-one-of/req '("ee211" "ee212")))))


(define passed-123? (pass/req "csc123"))

;; did this csc student pass the SE requirement? (307 OR 308+309)
(define passed-csc-se-req? : ReqFun
  (or!/req (pass/req "csc307")
          (and/req (pass/req "csc308")
                   (pass/req "csc309"))))

;; did this csc student pass the 'discrete' requirement (141 or 348)?
(define passed-discrete? : ReqFun
  (or!/req (pass/req "csc141")
           (or!/req (pass/req "csc348")
                    (ghost/req (took/req "csc349")))))

;; did this student get 4 units total from csc400, cpe400, or csc490/496.
(define got-special-problems-credit? : ReqFun
  (λ ([g : (Listof Grade-Record)])
    (define special-problems-courses
      '("csc400" "cpe400" "csc490" "csc496"))
    (for-each check-course special-problems-courses)
    (define-values (special-topics-grades other-grades)
      (partition (λ ([g : Grade-Record]) (member (gr-course g)
                                                 special-problems-courses))
                 g))
    (define special-topics-units (apply + (map gr-units special-topics-grades)))
    (cond [(<= 4 special-topics-units)
           ;; yay, they get credit for them, take them out of the pool
           (list other-grades)]
          ;; no, fail:
          [else '()])))

(define csc-special-problems-courses '("csc400" "cpe400" "csc490" "csc496"))
(define cpe-special-problems-courses '("cpe400"))

;; got 4 units of 400?
(define (got-4-units-of-400? [special-problems-courses : (Listof Course-Id)]) : ReqFun
  (λ ([g : (Listof Grade-Record)])
    (for-each check-course special-problems-courses)
    (define-values (special-topics-grades other-grades)
      (partition (λ ([g : Grade-Record])
                   (member (gr-course g)
                           special-problems-courses))
                 g))
    (define special-topics-units
      (apply + (map gr-units special-topics-grades)))
    (cond [(<= 4 special-topics-units)
           ;; yay, they get credit for them, take them out of the pool
           (list other-grades)]
          ;; no, fail:
          [else '()])))


;; how many units did this student earn from passing the course
(define (total-passed-units [g : (Listof Grade-Record)] [course : Course-Id])
  (check-course course)
  (apply + (map gr-units
                (filter (λ ([g : Grade-Record]) (equal? (gr-course g) course))
                        g))))

;; if this is a q2s term, return the list of courses, otherwise an empty list
(define (maybe-q2s-list [cc : CatalogCycle] [courses : (Listof Course-Id)])
  (cond [(member cc q2s-catalogs) courses]
        [else '()]))

;; represents the requirement for a technical elective
(define (passed-csc-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (append (hash-ref csc-te-course-table cc)
                             (maybe-q2s-list cc '("csc469" "csc365" "csc445")))))

;; represents the requirement for an upper-level technical elective
(define (passed-upper-level-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (hash-ref csc-ul-te-course-table cc)))

;; represents the requirement for a technical elective
(define (passed-se-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (append (hash-ref se-te-course-table cc)
                             (maybe-q2s-list cc '("csc225" "csc305")))))

;; represents the requirement for an upper-level technical elective
;; this one is gone on semesters, I think
(define (passed-upper-level-se-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (hash-ref se-ul-te-course-table cc)))

(define (passed-ee-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (append (hash-ref ee-te-sem-course-table cc)
                             (maybe-q2s-list cc '("ee409" "ee402")))))

;; represents the requirement for a cpe technical elective
(define (passed-cpe-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (append (hash-ref cpe-te-course-table cc)
                             (maybe-q2s-list cc '("csc203" "ee315" "cpe462")))))

;; passed the se-specific technical elective for se majors
(define (passed-se-specific-technical-elective? [cc : CatalogCycle]) : ReqFun
  (passed-one-of/req (append (hash-ref se-se-te-course-table cc)
                             (maybe-q2s-list cc '("csc484")))))

;; passed one of the lec-lab courses or a lec and a lab separately.
;; this abstraction is just barely okay.
(define (passed-ee-te-lec-lab-req? [cc : CatalogCycle]) : ReqFun
  (or!/req
   (passed-one-of/req (hash-ref ee-te-lec-lab-table cc))
   (and/req
    (passed-one-of/req (hash-ref ee-te-lec-table cc))
    (passed-one-of/req (hash-ref ee-te-lab-table cc)))))

;; passed the "final" ee TE requirement; there's inaccuracy
;; in e.g. disallowing taking 3 labs, assuming that the "other"
;; courses are all at least 3 units, etc.
(define (passed-ee-te-open-req? [cc : CatalogCycle]) : ReqFun
  (or!/req
   (passed-one-of/req (hash-ref ee-te-lec-lab-table cc))
   (or!/req
    (passed-one-of/req (hash-ref ee-te-lec-table cc))
    (passed-one-of/req (hash-ref ee-te-other-table cc)))))



(define ((make-TE-requirement-name [prefix : String]  #:sem [semester? : Boolean #f]) [i : Natural])
  : Symbol
  (string->symbol (~a prefix"-TE-" (if semester? "sem-" "") i)))

;; make a list of technical elective requirements for a given major
(define (make-TE-requirements [prefix : String] [req : CCReqFun] [n : Natural] #:sem [semester? : Boolean #f])
  : (Listof (Pair Symbol CCReqFun))
  (for/list
      ([i : Natural (in-range n)])
    (cons ((make-TE-requirement-name prefix #:sem semester?) i) req)))

;; signal an error if two requirements have the same name
(define (ensure-distinct-names [reqs : (Listof Requirement)]) : (Listof Requirement)
  (match (check-duplicates (map (inst first ReqName) reqs))
    [#f reqs]
    [other (error 'ensure-distinct
                  "duplicate requirement name: ~e"
                  other)]))

;; CAVEAT: NO WAY TO KNOW IF THE STUDENTS WILL TAKE AN EXTERNAL TE

(define-syntax ccparam
  (syntax-rules ()
      [(_ id exp) (λ ([id : CatalogCycle]) exp)]))

;; some names are associated with a fixed set of courses,
;; and not dependent on the catalog cycles:
(define simple-req-pairs
  (map
   (λ ([tup : (Pair (List Symbol) (Listof Course-Id))])
     : (Pair Symbol (CatalogCycle -> ReqFun))
     (cons (car (car tup))
           (λ ([cc : CatalogCycle])
             (passed-one-of/req (cdr tup)))))
   simple-group-courses))

;; making a big table prevents bad collisions
;; when you add something to this table, also add it to the supervisory
;; table in supervisory.rkt
(define req-table : (Immutable-HashTable Symbol (CatalogCycle -> ReqFun))
  (make-immutable-hash
   (append
    simple-req-pairs
   `((circuits . ,(ccparam
                   cc
                   passed-circuits?))
     (circuits-lab . ,(ccparam
                       cc
                       passed-circuits-lab?))
     (cpe-circuits-lab . ,(ccparam
                           _
                           passed-cpe-circuits-lab?))
     (cpe-TE/400 . ,(ccparam
                     cc
                     (or!/req (got-4-units-of-400? cpe-special-problems-courses)
                              (passed-cpe-technical-elective? cc))))
     (cpe-TE/123 . ,(ccparam cc
                      (or!/req passed-123?
                               (passed-cpe-technical-elective? cc))))
     (cpe-signals . ,(ccparam _ (or!/req (pass/req "ee228")
                                         (and/req (pass/req "cpe327")
                                                  (pass/req "cpe367")))))
     ;; this could be tighter... it fails to really check the 11 unit requirement.
     ;; I think this is good enough for forecasting.
     (ee-TE-0 . ,passed-ee-te-lec-lab-req?)
     (ee-TE-1 . ,passed-ee-te-lec-lab-req?)
     (ee-TE-2 . ,passed-ee-te-open-req?)
     
     ;; yikes, let's get ever
     (upper-level-csc-TE
      . ,passed-upper-level-technical-elective?)
     (csc-TE/123
      . ,(ccparam
          cc
          (or!/req passed-123?
                   (passed-csc-technical-elective? cc))))
     (csc-TE/special-problems
      . ,(ccparam
          cc
          (or!/req got-special-problems-credit?
                   (passed-csc-technical-elective? cc))))
     
     (upper-level-se-TE
      . ,passed-upper-level-se-technical-elective?)
     (se-elective
      . ,passed-se-specific-technical-elective?)
     (special-problems/se-TE
      . ,(ccparam
          cc
          (or!/req got-special-problems-credit?
                   (passed-se-technical-elective? cc))))
     (se-TE/123
      . ,(ccparam
          cc
          (or!/req passed-123?
                   (passed-se-technical-elective? cc))))
     (distributed
      . ,(ccparam
          _
          (or!/req (pass/req "csc364")
                   (and/req (pass/req "cpe464")
                            (pass/req "csc469")))))

     (ee-senior-design-lab-1
      . ,(ccparam _ (or!/req (or!/reqlist/pass '("ee4463" "ee4465"))
                            (ghost/req (pass/req "ee461")))))

     (ee-senior-design-lab-2
      . ,(ccparam _ (or!/req (or!/reqlist/pass '("ee4464" "ee4466"))
                             (ghost/req (pass/req "ee462")))))
     )
   ;; n should be the largest number of TE requirements used in a flowchart
   (make-TE-requirements "csc" passed-csc-technical-elective? 5)
   (make-TE-requirements "cpe" passed-cpe-technical-elective? 5)
   (make-TE-requirements "se" passed-se-technical-elective? 3)

   (make-TE-requirements "csc" passed-csc-technical-elective? 4 #:sem #t)
   (make-TE-requirements "cpe" passed-cpe-technical-elective? 4 #:sem #t)
   (make-TE-requirements "se" passed-se-technical-elective? 4 #:sem #t)
   (make-TE-requirements "ee" passed-ee-technical-elective? 4 #:sem #t)
   )))

;; Used to check that these names have entries in supervisory.rkt
(define course-group-names : (Listof Symbol) (hash-keys req-table))

(define (req-lookup [spec : (U Symbol String)] [cc : CatalogCycle]) : ReqFun
  ((hash-ref req-table spec (λ ()
                              (error 'req-lookup
                                     "no such symbolic requirement: ~e"
                                     spec)))
   cc))

(define ((spec->req [cc : CatalogCycle]) [spec : (U String Symbol)]) : Requirement
  (cond [(string? spec) (req spec)]
        [(symbol? spec) (list (list spec) (req-lookup spec cc))]))

(define (all-of-these [cc : CatalogCycle]
                      [s : (Listof (U String Symbol))])
  (map (spec->req cc) s))

(define (req [course-id : Course-Id]) : Requirement
  (list course-id (pass/req course-id)))

(define computing-common-requirements
  : (Listof Requirement)
  (list (list "csc101" passed-101?)
        (list "csc202" passed-data-structures?)
        (list "csc203" passed-bigger-projects?)))

;; NB because of the "cut" style of checking, it's important to put
;; technical electives last; otherwise, a course like 307 could be
;; counted as a technical elective rather than satisfying the SE requirement.

(define (common-csc-requirements [cc : CatalogCycle])
  (append
   computing-common-requirements
   ;; NB: 123 is treated like a TE to allow transfer students not to take it.
   (list (list "csc225" passed-225?)
         ;; 357 must appear after 225
         (req "csc357")
         ;; this is an approximation... apparently, students taking 308
         ;; are *required* to take 309. We can express this using our
         ;; system, but interpreting the results could be hard, because
         ;; students that are lacking the csc-SE requirement might be
         ;; lacking both, or just 309. It would look somethnig like this...
         #;(list '(csc-SE) (or!/req (and!/req (pass/req "csc307" passed-technical-elective?))
                                    (and!/req (pass/req "csc308" "csc309"))))
         ;; this is the simplified version:
         (list '(csc-SE) (passed-one-of/req '("csc307" "csc308")))
         (list "csc348" passed-discrete?)
         (req  "csc349")
         (req "csc430")
         (req "csc445")
         (req "csc453")
         
         )
   (all-of-these
    cc
    '(;; this must occur before other TE requirements or the greedy
      ;; nature of matching could mark a satisfied requirement
      ;; as unsatisfied
      upper-level-csc-TE
      csc-TE/123
      csc-TE/special-problems))))


(define (make-90-csc-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CSC) cc)
        (append
         (common-csc-requirements cc)
         (list (req  "cpe315"))
         (all-of-these
          cc
          (append
           '(ethics
             csc-sp-1
             csc-sp-2)
           ;; catalog 6 + 1 (for 431) - ul,csc/123,csc/specialproblems = 4 left: (?)
           (build-list 5 (make-TE-requirement-name "csc"))))         
         ))) 

(define (make-21-csc-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CSC) cc)
        (append
         (common-csc-requirements cc)
         (list (req "cpe315"))
         (all-of-these
          cc
          (append
           '(ethics
             security
             csc-sp-1
             csc-sp-2)
           ;; catalog 7 - ul,csc/123,csc/specialproblems = 4 left:
           (build-list 4 (make-TE-requirement-name "csc"))))
         )))

(define (make-22-csc-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CSC) cc)
        (append
         (common-csc-requirements cc)
         (all-of-these
          cc
          (append
           '(ethics
             "csc365"
             distributed
             security
             csc-sp-1
             csc-sp-2)
           ;; catalog 6 - ul,csc/123,csc/specialproblems = 3 left:
           (build-list 3 (make-TE-requirement-name "csc"))))
         )))


(define common-semester-computing : (Listof Requirement)
  (list (list "csc1000" passed-csc1000?)
        (list "csc1001" passed-csc1001?)
        (list "csc1024" passed-csc1024?)
        (list "csc2001" passed-csc2001?)
        (list "csc2050" passed-csc2050?)
        (list "csc3201" passed-csc3201?)))

(define (make-26-csc-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CSC) cc)
        (append
         common-semester-computing
         (list (list "cpe2300" passed-cpe2300?)
               (list "csc3001" passed-csc3001?)
               (list "csc4553" passed-csc4553?)
               (list "csc3100" passed-csc3100?)
               (list "csc3300" passed-csc3300?)
               (list "csc3449" passed-csc3449?))
        (all-of-these
         cc
         (append
          '(csc-sp)
          (build-list 4 (make-TE-requirement-name "csc" #:sem #t)))))))

;; upcoming: databases becomes required.

;; the master list of requirements
(define (common-se-requirements [cc : CatalogCycle]) : (Listof Requirement)
  (append
   computing-common-requirements
   (list (list "csc225" passed-225?)
         (req "csc357")
         (req  "csc305")
         (req  "csc308")
         (req  "csc309")
         (list "csc348" passed-discrete?)
         )
   (all-of-these
    cc
    '("csc349"
      "csc402"
      "csc405"
      "csc406"
      "csc430"
      "csc484"
      upper-level-se-TE
      special-problems/se-TE
      se-TE/123))
))

(define 2017-2019-se-requirements : (Listof Requirement)
  (append
   (common-se-requirements "2017-2019")
   (list (req "csc300")
         (req "csc491")
         (req "csc492"))
   ;; 20 TE units minus upper-level (above) minus special problems
   (all-of-these
    (ann "2017-2019" CatalogCycle)
    (build-list 3 (make-TE-requirement-name "se")))))
;; count TEs

(define (make-901-se-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(SE) cc)
        (append
   (common-se-requirements cc)
   (all-of-these cc (append
                     '(ethics "csc365")
                     ;; 16 TE units minus upper-level minus special problems
                     (build-list 2 (make-TE-requirement-name "se")))))))


(define (make-26-se-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(SE) cc)
        (append
         common-semester-computing
         (list (list "csc3001" passed-csc3001?)
               (list "csc3100" passed-csc3100?)
               (list "csc3300" passed-csc3300?)
               (list "csc3449" passed-csc3449?)
               (list "csc4160" passed-csc4160?)
               (list "csc4161" passed-csc4161?))
        (all-of-these
         cc
         (append
          '(se-databases
            se-elective
            )
          (build-list 2 (make-TE-requirement-name "se" #:sem #t)))))))

;; NB: These include TE requirements which will soak up e.g. 315, but
;; also non-TE requirements, so be sure to put them between concrete requirements
;; and TE requirements
(define (common-cpe-requirements [cc : CatalogCycle]) : (Listof Requirement)
  (append
   computing-common-requirements
   (list (req "csc357"))
   (append
    (all-of-these
     cc
     (append
      `("cpe133"
       "cpe233"
       "cpe350"
       "cpe450"
       "csc453"
       "cpe464"
       "csc348"
       cpe-TE/400
       cpe-TE/123)
      )))
   ))

(define 2017-2019-cpe-requirements
  (append
   (all-of-these
    (ann "2017-2019" CatalogCycle)
    '("cpe315"
      "cpe329"
      cpe-sp-1
      cpe-sp-2))
   (common-cpe-requirements "2017-2019")
   (all-of-these (ann "2017-2019" CatalogCycle)
                 (build-list 2 (make-TE-requirement-name "cpe")))
      ))


(define (make-901-cpe-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CPE) cc)
        (append
         (all-of-these
          cc
          '(cpe-arch
            microcon
            circuits cpe-circuits-lab
            "ee211" "ee241"
            "ee212" "ee242"
            cpe-signals
            "ee306" "ee346"
            "ee307" "ee347"
            cpe-sp-1
            cpe-sp-2))
         (common-cpe-requirements cc)
         (all-of-these
          cc
          (build-list 2 (make-TE-requirement-name "cpe")))
      
         )))

(define (make-2022-cpe-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CPE) cc)
        (append
         (all-of-these
          cc
          '(cpe-arch
            microcon2
            "ee115" "ee145"
            "ee215" "ee245"
            "ee315"
            cpe-signals
            cpe-security
            cpe-sp-1
            cpe-sp-2))
         (common-cpe-requirements cc)
         (all-of-these
          cc
          (build-list 3 (make-TE-requirement-name "cpe"))))))

(define (make-26-cpe-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(CPE) cc)
        (append
         common-semester-computing
         (list (list "cpe2300" passed-cpe2300?)
               (list "cpe2301" passed-cpe2301?)
               (list "cpe3300" passed-cpe3300?)
               (list "cpe3160" passed-cpe3160?)
               (list "csc4553" passed-csc4553?)
               (list "cpe4464" passed-cpe4464?)
               (list "ee2211"  passed-ee2211?)
               (list "ee2241"  passed-ee2241?))
        (all-of-these
         cc
         (append
          '(cpe-sp-sem-1
            cpe-sp-sem-2)
          ;; 203 counts for one of those... ignoring this for now
          ;; *also* so does senior project 461/462, *and* ee315
          ;; up to 8 units can be any 2k-5k course in CENG or BCSM
          (build-list 3 (make-TE-requirement-name "cpe" #:sem #t)))))))

;;;;;
;;
;; ELECTRICAL ENGINEERING
;;
;;;;;

(define common-ee-requirements-list
  '("cpe133" "cpe233"
             ;; slight approximation, should be (or (and ... ...) (and ... ...))
             circuits circuits-lab
             ;; check to make sure IME courses aren't filtered out
             "ee212" "ee242"
             "ee228"
             "ee255" "ee295"
             "ee302" "ee342"
             "ee306" "ee346"
             "ee307" "ee347"
             "ee308" "ee348"
             "ee314"
             "cpe328"
             "cpe368"
             ee-microcon
             "ee335" "ee375"
             "ee402"
             "ee409" "ee449"
             "ee460"
             ee-sp-1 ee-sp-2
             ee-TE-0 ee-TE-1 ee-TE-2
             ))

;; only valid for 2019-2020 and 2020-2021...
(define (make-901-ee-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(EE) cc)
          (append
           (list (list "csc101" ee-passed-101?)
                 (list "ee211" ee-passed-211?)
                 (list "ee241" ee-passed-241?)
                 (list "ee111" passed-ee111?)
                 (list "ee151" passed-ee151?))
           
           (all-of-these
            cc
            common-ee-requirements-list))))

;; modeling general concentration only...
(define (make-26-ee-requirements [cc : CatalogCycle]) : LACAR
  (cons (list '(EE) cc)
        (append
         (list (list "csc1001" passed-csc1001?)
               (list "ee2211" passed-ee2211?)
               (list "ee2241" passed-ee2211?)

               (list "ee1111" passed-ee1111?)
               (list "ee2212" passed-ee2212?)
               (list "ee2328" passed-ee2328?)
               (list "ee3302" passed-ee3302?)
               (list "ee3306" passed-ee3306?)
               (list "ee3308" passed-ee3308?)
               (list "ee3255" passed-ee3255?)
               (list "ee3335" passed-ee3335?)
               (list "ee3329" passed-ee3329?)
               (list "ee4314" passed-ee4314?)

               (list "cpe2300" passed-cpe2300?)
               (list "cpe2301" passed-cpe2301?)
               )
         (all-of-these
          cc
          '(ee-senior-design-lab-1
            ee-senior-design-lab-2
            "ee4459"))
         (list ;; must delay this check to allow ghost check for senior design...
          (list "ee4461" passed-ee4461?)
          (list "ee4462" passed-ee4462?))
         (all-of-these
            cc
            ;; 15 units from technical electives. ignoring complex rules
            ;; about upper- and lower-level lists.
            (build-list 3 (make-TE-requirement-name "ee" #:sem #t))))))



(define-type LAC (List Any CatalogCycle))
(define-type LACAR (Pairof LAC (Listof Requirement)))


(define program-requirements
  : (Immutable-HashTable LAC (Listof Requirement))
  (make-immutable-hash
   (ann 
   (append
    (ann (list
          (let ([cc : CatalogCycle "2017-2019"])
            (cons
             (list '(CSC) cc)
             (append
              (common-csc-requirements cc)
              (all-of-these
               cc
               (append
                '("cpe315"
                  "csc431"
                  "csc300"
                  "csc491"
                  "csc492")
                ;; 24 TE units minus upper-level (above) minus special-problems = 4 courses:
                (build-list 4 (make-TE-requirement-name "csc"))))
              )))
          )
         (Listof (Pairof LAC (Listof Requirement))))
    (ann (list
          ;; CSC
          (make-90-csc-requirements "2019-2020")
          (make-90-csc-requirements "2020-2021")
          (make-21-csc-requirements "2021-2022")
          (make-22-csc-requirements "2022-2026")
          (make-26-csc-requirements "2026-2028")
          ;; SE
          (cons (list '(SE) (ann "2017-2019" CatalogCycle)) 2017-2019-se-requirements)
          (make-901-se-requirements "2019-2020")
          (make-901-se-requirements "2020-2021")
          (make-901-se-requirements "2021-2022")
          (make-901-se-requirements "2022-2026")
          (make-26-se-requirements "2026-2028")
          ;; CPE
          (cons (list '(CPE) (ann "2017-2019" CatalogCycle)) 2017-2019-cpe-requirements)
          (make-901-cpe-requirements "2019-2020")
          (make-901-cpe-requirements "2020-2021")
          (make-901-cpe-requirements "2021-2022")
          (make-2022-cpe-requirements "2022-2026")
          (make-26-cpe-requirements "2026-2028")
          ;; EE
          (make-901-ee-requirements "2019-2020")
          (make-901-ee-requirements "2020-2021")
          (make-901-ee-requirements "2021-2022")
          (make-901-ee-requirements "2022-2026")
          (make-26-ee-requirements "2026-2028")
          )
         (Listof (Pairof LAC (Listof Requirement)))))
   (Listof (Pairof LAC (Listof Requirement))))))

(for ([tups (hash->list program-requirements)])
  (ensure-distinct-names (cdr tups)))

;; for use in checking for specific courses:
(define pass-requirement pass/req)
(define pass-with-c-requirement passc/req)
(define pass-in-qtr-requirement pass-in-qtr/req)
(define pass-with-c-in-qtr-requirement pass/c-in-qtr/req)
(define took-in-qtr-requirement took-in-qtr/req)

;; return a list of the names of the student's unsatisfied requirements
(define (missing-requirements [rs : (Listof Requirement)]
                              [gr : (Listof Grade-Record)]) : (Listof ReqName)
  (define-values (_ missing)
    (for/fold : (values (Listof (Listof Grade-Record))
                        (Listof ReqName))
      ([grs : (Listof (Listof Grade-Record)) (list gr)]
       [missing : (Listof ReqName) '()])
      ([requirement (in-list rs)])
      (define ways-of-satisfying-req
        (remove-duplicates (apply append (map (second requirement) grs))))
      (match ways-of-satisfying-req
        ;; failed this requirement; put it on the list and keep going
        ['() (values grs (cons (first requirement) missing))]
        [ways (values ways missing)])))
  (reverse missing))

(module+ test
  (require typed/rackunit)

  (check-equal? (got-special-problems-credit?
                 '((2178 "csc101" 4 "A")
                   (2178 "csc400" 1 "A")
                   (2178 "csc101" 4 "A")
                   (2178 "csc101" 4 "A")
                   (2178 "csc490" 1 "A")
                   (2178 "csc490" 1 "A")
                   (2178 "csc101" 4 "A")))
                '())

  (check-equal? (got-special-problems-credit?
                 '((2178 "csc101" 4 "A")
                   (2178 "csc400" 1 "A")
                   (2178 "csc102" 4 "A")
                   (2178 "csc103" 4 "A")
                   (2178 "cpe400" 2 "A")
                   (2178 "csc490" 1 "A")
                   (2178 "csc104" 4 "A")))
                '(((2178 "csc101" 4 "A")
                   (2178 "csc102" 4 "A")
                   (2178 "csc103" 4 "A")
                   (2178 "csc104" 4 "A"))))
  
  (check-equal?
   ((or!/req (pass/req "cpe100")
             (pass/req "csc101"))
    '((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '())

  (check-equal?
   ((or!/req (pass/req "cpe100")
             (pass/req "csc101"))
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A"))))

  (check-equal?
   ((pass/req "cpe100")
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "D")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A"))))

  (check-equal?
   ((passc/req "cpe100")
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "D")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '())

  (check-equal?
   ((pass-in-qtr/req "cpe100" 2178)
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "D")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A"))))

  (check-equal?
   ((pass/c-in-qtr/req "cpe100" 2178)
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A"))))
  
  (check-equal?
   ((pass/c-in-qtr/req "cpe100" 2178)
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A"))))

  (check-equal?
   ((pass-in-qtr/req "cpe100" 2174)
    '((2178 "csc400" 4 "A")
      (2178 "cpe100" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '())

  (check-equal?
   ((or!/req (pass/req "cpe100")
             (pass/req "csc101"))
    '((2178 "csc400" 4 "A")
      (2178 "csc101" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   '(((2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")
      (2178 "csc400" 4 "A")))
   "zz1")
  
  (check-equal?
   (passed-101? '((2138 "cpe100" 4 "CR")
                  (2138 "csc123" 4 "A")
                  (2142 "csc102" 4 "A")))
   (list '((2138 "cpe100" 4 "CR")
           (2138 "csc123" 4 "A")
           (2142 "csc102" 4 "A"))))

  (check-equal?
   ((passed-cpe-technical-elective? "2017-2019")
    '((2178 "csc100" 4 "A")
      (2178 "csc101" 4 "A")
      (2178 "csc100" 4 "A")
      (2178 "csc100" 4 "A")))
   '())

  (check-equal?
   ((passed-cpe-technical-elective? "2017-2019")
    '((2178 "csc100" 4 "A")
      (2178 "csc101" 4 "A")
      (2178 "csc530" 4 "A")
      (2178 "csc100" 4 "A")))
   '(((2178 "csc100" 4 "A")
      (2178 "csc101" 4 "A")
      (2178 "csc100" 4 "A"))))


  (check-equal? (missing-requirements
                 (hash-ref program-requirements '((CSC) "2019-2020"))
                 '((2198 "csc203" 4000 "A")
                   (2202 "cpe315" 4000 "B")
                   (2202 "csc357" 4000 "A")
                   (2202 "csc348" 4000 "A")
                   (2202 "math344" 4000 "B-")
                   (2204 "csc300" 0 "W")
                   (2204 "csc307" 4000 "A-")
                   (2204 "csc349" 4000 "C+")
                   (2212 "csc321" 4000 "CR")
                   (2212 "csc430" 4000 "A")
                   (2212 "csc445" 4000 "A-")
                   (2214 "cpe419" 4000 "CR")
                   (2214 "csc453" 4000 "B-")
                   (2214 "csc365" 4000 "B+")
                   (2218 "csc300" 4000 "A")
                   (2218 "csc480" 4000 "B+")
                   (2222 "csc366" 4000 "B")
                   (2222 "csc431" 4000 "C+")
                   (2222 "csc481" 4000 "A-")
                   (2222 "csc491" 2000 "A")))
                ;; wrong but should not contain 225...
                '((csc-sp-2) (csc-TE-3) (csc-TE-4)))

  ;; not a part of this file any more...
  #;((check-equal? (apply
                 +
                 (map
                  (inst second Any Real Any)
                  (map
                   requirement-work
                   (map (inst first String Any) csc-requirements))))
                88)

  (check-equal? (apply
                 +
                 (map
                  (inst second Any Real Any)
                  (map
                   requirement-work
                   (map (inst first String Any) cpe-requirements))))
                ;; REGRESSION TEST:
                55))

  (define 2017-2019-csc-requirements
    (hash-ref program-requirements '((CSC) "2017-2019")))
  (check-equal? (missing-requirements 2017-2019-csc-requirements '())
                (map (inst first ReqName Any) 2017-2019-csc-requirements))

  
  (check-equal? (missing-requirements 2017-2019-cpe-requirements '())
                (map (inst first ReqName Any) 2017-2019-cpe-requirements))

  (check-equal? (missing-requirements 2017-2019-csc-requirements
                                      '((2178 "csc202" 4 "A")))
                (remove* '("csc101" "csc202")
                         (map (inst first ReqName Any) 2017-2019-csc-requirements))))

;; what are the requirements of a typical transfer student?
#;(missing-requirements (hash-ref program-requirements '((CSC) "2020-2021"))
                      '((2198 "csc123" 4 "A")
                        (2202 "csc101" 4 "A")
                        (2204 "csc202" 4 "A")
                        (2204 "csc225" 4 "A")))

;; what are the requirements of an incoming first-year?
#;(missing-requirements (hash-ref program-requirements '((CSC) "2026-2028"))
                      '())

(missing-requirements
 (hash-ref program-requirements '((EE) "2026-2028"))
 '((2238 "cpe133" 4000 "B")
    (2238 "ee143" 1000 "A-")
    (2238 "ee212" 3000 "C+")
    (2238 "ee242" 1000 "A")
    (2242 "cpe233" 0 "F")
    (2242 "ee228" 0 "W")
    (2242 "ee306" 3000 "D-")
    (2242 "ee346" 1000 "A")
    (2244 "ee228" 4000 "C+")
    (2244 "ee255" 3000 "C")
    (2244 "ee295" 1000 "A-")
    (2248 "cpe233" 4000 "A")
    (2248 "cpe328" 3000 "D")
    (2248 "cpe368" 1000 "B")
    (2252 "ee302" 3000 "B")
    (2252 "ee307" 0 "D+")
    (2252 "ee314" 3000 "B")
    (2252 "ee342" 1000 "A-")
    (2252 "ee347" 1000 "A-")
    (2254 "ee307" 3000 "A")
    (2254 "cpe329" 4000 "C+")
    (2254 "ee335" 4000 "B")
    (2254 "ee375" 1000 "A-")
    (2258 "ee308" 3000 "B+")
    (2258 "ee348" 1000 "A-")
    (2258 "cpe441" 4000 "B")
    (2258 "ee470" 3000 "C+")
    (2258 "ee471" 1000 "B+")
    (2262 "ee402" 0 "F")
    (2262 "ee409" 3000 "B+")
    (2262 "ee449" 1000 "A")
    (2262 "ee460" 2000 "A-")
    (2262 "cpe541" 4000 "C-")
    (2264 "ee425" 0 "W")
    (2264 "ee455" 0 "W")
    (2264 "ee461" 2000 "A")
    (2264 "ee470" 3000 "B+")
    (2264 "ee471" 1000 "A-")))