#lang typed/racket/base


;; this file provides a list of all the students, using data from the ad-hoc progress report.
;; UPDATE: as of 2018-09-14, it omits graduate students in fetch-mapping using csgrad
;; and eegrad materialized views.

(provide (struct-out Student)
         get-students
         get-students-incl-current-enrolls
         use-localhost?
         student-grades-in-course)

(: get-students (String -> (Listof Student)))

(: use-localhost? (Parameterof Boolean))

(require "../types.rkt"
         "../credentials.rkt"
         (only-in racket/list empty? first group-by)
         racket/match)

(define-predicate nn-real? Nonnegative-Real)

;; represents a student
(struct Student ([id : Id]
                 [major : Major-Abbr]
                 [grades : (Listof Grade-Record)]
                 [entry-qtr : (U Qtr 'pre-poly)]
                 [expected-graduation-qtr : (U Qtr 'future 'no-data)])
  #:transparent)

;; a student is an id plus a list of grade records
(define-type Id String)
(define-type MaybeQtr (U Natural False))

(define use-localhost? (make-parameter #f))

(require/typed db/base
               [#:opaque SqlNull sql-null?])

(require/typed "../fetch-mapping.rkt"
               [student-grades-cache
                (String -> (Listof (Pairof String Grade-Record)))]
               [latest-student-grades-cache
                (-> (Listof (Pairof String Grade-Record)))]
               [course-enrollment-cache
                (-> (Listof (Vector Id Qtr Course-Id Natural)))]
               [no-grade-students-cache
                (String -> (Listof (List Id String)))]
               [majors-cache
                (String -> (Listof (Vector String String
                                           (U SqlNull Qtr)
                                           String)))])

(define-predicate lolostring? (Listof (Listof String)))

;; turn cached grade data into a hash table
(define (rows->student-grades-table [rows : (Listof (Pairof String Grade-Record))])
  : (Immutable-HashTable Id (Listof Grade-Record))
    (make-immutable-hash
     (map (λ ([g : (Listof (Pairof String Grade-Record))]) : (Pairof Id (Listof Grade-Record))
            (cons ((inst first String) (first g)) ; id
                  (map (inst cdr Any Grade-Record) g) ; grades
                  ))
          (group-by (inst first String) rows))))

;; given a version, get a list of students, using the ad-hoc table
(define (get-students [version : String]) : (Listof Student)

  (define rows (student-grades-cache version))

  (when (empty? rows)
    (error 'get-students "no rows. probably bad version: ~e" version))
  
  (define student-grades-table (rows->student-grades-table rows))

  (define major-table-query-result (majors-cache version))

  (define students : (Listof Student)
    (map
     (λ ([l : (Vector String String (U SqlNull Qtr) String)]) : Student
       (define expected-grad
         (cond [(equal? version "2176-1") 'no-data]
               [else
                (match (vector-ref l 3)
                  ["NONE" 'future]
                  [(and (? string?)
                        (regexp #px"^[0-9]{4}$" (list m)))
                   (assert (string->number m) exact-nonnegative-integer?)])]))
       (define id (assert (vector-ref l 0) string?))
       (Student id
                (cast (vector-ref l 1) Major-Abbr)
                (hash-ref student-grades-table id (λ () '()))
                (match (vector-ref l 2)
                  [(? exact-nonnegative-integer? n) n]
                  [(? sql-null?) 'pre-poly])
                expected-grad))
     major-table-query-result))
  
  (when (= (length rows) 0)
    (error 'get-students
           "no students found for version ~v"
           version))
  (printf "total rows: ~v\n" (length rows))
  students)

;; given a term number, return a hash mapping ids to courses being taken (and how
;; many units are being attempted)
(define (course-enrollments [term : CPTN])
  : (Immutable-HashTable Id (Listof (List Course-Id Natural)))
  (define this-term-vecs : (Listof (Vector Id Qtr Course-Id Natural))
    (filter (λ ([v : (Vector Id Qtr Course-Id Natural)])
              (equal? (vector-ref v 1) term))
            (course-enrollment-cache)))
  (define grouped
    (group-by (λ ([v : (Vector Id Qtr Course-Id Natural)]) : Id (vector-ref v 0))
              this-term-vecs))
  (define reduced
    (map (λ ([g : (Listof (Vector Id Qtr Course-Id Natural))])
           : (Pairof Id (Listof (List Course-Id Natural)))
           (cons (vector-ref (first g) 0)
                 (map (λ ([v : (Vector Id Qtr Course-Id Natural)])
                        (list (vector-ref v 2) (vector-ref v 3)))
                      g)))
         grouped))
  (make-immutable-hash reduced))

(define-predicate id-and-major? (List Id Major-Abbr))

;; Since the "allmajors" file for a version is captured during the following term,
;; the version used here should probably be the same as the one used for get-students
;; but the enrollments should come from the following term.
(define (first-quarter-students
          [version : String]
          [current-term : CPTN])
  : (Listof Student)
  (define no-grade-students (no-grade-students-cache version))
  (define (v0 [v : (List Id (U Major-Abbr False))]) : Id (car v))
  (define (v1 [v : (List Id String)]) : String (cadr v))
  (define simplified : (Listof (List Id (U Major-Abbr False)))
    (map (λ ([v : (List Id String)])
           : (List Id (U Major-Abbr False))
           (list (car v)
                 (maybe-plan-computing-major (cadr v))))
         no-grade-students))
  (define grouped (group-by v0 simplified))
  ;; this seems like way too much code, sad face:
  (define reduced (map (λ ([g : (Listof (List Id (U Major-Abbr False)))])
                         : (List Id Major-Abbr)
                         ;; exactly one major should be a computing major
                         (define computing-major-tuples
                           : (Listof (List Id Major-Abbr))
                           (filter id-and-major? g))
                         (cond [(= 1 (length computing-major-tuples))
                                (first computing-major-tuples)]
                               [else
                                (error 'find-majors
                                       "found more than one computing major: ~e"
                                       computing-major-tuples)]))
                       grouped))
  (for/list ([pr : (List Id Major-Abbr) reduced]) : (Listof Student)
    (define id (car pr))
    (Student id
             (cadr pr)
             '()
             current-term
             'no-data)))

;; take a list of students, update by adding currently enrolled classes, including
;; for students that don't occur in the list.
(define (with-current-courses [students : (Listof Student)]
          [current-term : CPTN]) : (Listof Student)
  (define enrollments (course-enrollments current-term))
  (for/list ([student students])
    (match-define (Student id major grades entry-qtr grad-qtr) student)
    (define current-courses : (Listof Grade-Record)
      (for/list ([course-and-units : (List Course-Id Natural)
                                   (hash-ref enrollments id (λ () '()))]
                 ;; filter out courses with zero units attempted
                 ;; these appear to be labs of course with same # ?
                 #:when (< 0 (cadr course-and-units)))
        (list current-term
              (car course-and-units)
              (cadr course-and-units)
              'now-enrolled)))
    (Student
     id major 
     (append grades current-courses)
     entry-qtr
     grad-qtr)))


;; does this string start with a computing prefix?
(define (starts-with-computing-prefix? [s : String]) : Boolean
  (and (or (regexp-match? #px"CSC " s)
           (regexp-match? #px"SE " s)
           (regexp-match? #px"CPE " s)
           (regexp-match? #px"EE " s))
       #t))

;; what computing major does this start with?
(define (maybe-plan-computing-major [s : String]) : (U Major-Abbr False)
  (cond [(regexp-match? #px"CSC " s) "CSC"]
        [(regexp-match? #px"SE " s) "SE"]
        [(regexp-match? #px"CPE " s) "CPE"]
        [(regexp-match? #px"EE " s) "EE"]
        [else #f]))

;; given a student and a course, return a list of their grades in that course
(define (student-grades-in-course [s : Student] [c : Course-Id]) : (Listof Grade-Record)
  (filter (λ ([r : Grade-Record]) (equal? (gr-course r) c)) (Student-grades s)))

;; DEBUGGING CODE TO LOOK AT A PARTICULAR STUDENT:
#;(filter (λ ([s : Student]) (equal? s
                                     ;(substring (first s) 0 5)
                                     "XXX"))
          students)

;; return the students including those taking their first courses now.
;; include the current courses in their list of courses taken
(define (get-students-incl-current-enrolls [version : String]
                                           [current-term : CPTN])
  (with-current-courses
      (append (get-students version)
              (first-quarter-students version current-term))
    current-term))

;(define e (get-students-incl-current-enrolls "2266-1" 2268))
