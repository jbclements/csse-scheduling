#lang racket

(require rackcheck
         "../schedule-availability-sanity.rkt")

(define gen:avail-sexp
  (gen:choice
   (gen:one-of '(tt-standard
                 tt-first-year
                 tt-second-year
                 lec-standard
                 absent))
   (gen:tuple (gen:const 'total)
              (gen:map
               gen:real
               (λ (x) (inexact->exact (* x 30)))))
   (gen:tuple
    (gen:tuple (gen:const 'f)
               (gen:map
                gen:real
                (λ (x) (inexact->exact (* x 30)))))
    (gen:tuple (gen:const 's)
               (gen:map
                gen:real
                (λ (x) (inexact->exact (* x 30))))))))

#;(sample gen:avail-sexp)
(check-property
 (property ([avail-sexp gen:avail-sexp])
           (equal? (availability->total-wtus avail-sexp 'no-data)
                   (availability->total-wtus/old avail-sexp 'no-data #:sem #t))))
