#lang r7rs

(import (scheme base)
          (a-d sat logger)
          (a-d sat cnf)
          (a-d sat dimacs-parser)
          (a-d sat cdcl standard)
          (a-d sat cdcl verify-cdcl))






(define examples (list (parse-dimacs-file "cnf-samples/ex1.DIMACS")
                       (parse-dimacs-file "cnf-samples/ex2.DIMACS")
                       (parse-dimacs-file "cnf-samples/ex3.DIMACS")
                       (parse-dimacs-file "cnf-samples/ex4.DIMACS")
                       (parse-dimacs-file "cnf-samples/ex5.DIMACS")
                       (parse-dimacs-file "cnf-samples/ex6.DIMACS")))






(define (test)
  (define valid-cntr 0)
  (define invalid-cntr 0)
  
  (let loop
    ((lst examples))
  
    (if (not (null? lst))
        (begin
          (log-info "Processing cdcl for:" (formula->string (car lst))) (newline)
          (let* ((cdcl-output (cdcl (car lst)))
                 (verify  (verify-cdcl (car lst) cdcl-output)))
            (if (string=? verify "valid")
                (set! valid-cntr (+ valid-cntr 1))
                (set! invalid-cntr (+ invalid-cntr 1)))
            (log-info "cdcl-output is" verify)
            (newline)
            (loop (cdr lst))))
        (begin
          (log-info (number->string valid-cntr) "/" (number->string (length examples)) "valid")
          (log-info (number->string invalid-cntr) "/"  (number->string (length examples)) "invalid")))))
  (test)