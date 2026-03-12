#lang r7rs


(define-library (cdcl)
  (export verify-cdcl)
  (import (scheme base)
          (a-d scheme-tools)
          (a-d sat cnf)
          (a-d sat cdcl standard)
          (a-d sat logger)
          (a-d sat interpretation)
          (a-d sat dimacs-parser)
          (prefix (a-d stack linked) stack:))
  (begin



(define (rup cnf bewijs)
  (define S (stack:new))
  (define bewijs-formule (parse-dimacs-file bewijs))
  (define all-clauses (append (reverse (clauses bewijs-formule)) (clauses cnf)))
  (define mark (make-vector (+ (number-of-clauses bewijs-formule) (number-of-clauses cnf)) #f))

  (define (find-clause-index clause regels)
    (let loop
      ((regels regels) (index 0))
      (cond
        ((null? regels) #f)
        ((equal? clause (car regels)) index)
        (else (loop (cdr regels) (+ index 1))))))
  
  (define (mark! c)
    (log-info "Marking  clause:" (clause->string c))
    (vector-set! mark (find-clause-index c all-clauses) #t))

  (define (clause->interpret lits)
    (let 
      ((res (make-vector (length lits))))    
      (for-each (lambda (lit)  (vector-set! res (- (variable lit) 1) (not (negation? lit))))
                lits)
      (make-interpret res '())))

  (define (toevoeg-interpret lits interpret)
    (let loop
      ((liter lits))
      
      (cond ((null? liter) '())
            ((or (unknown? interpret (car liter))
                 (true? interpret (car liter)))
             (true! interpret (car liter))
             (loop (cdr liter)))
            (else  (loop (cdr liter)))))
    (log-info "New interpret: " (interpret->string interpret)))
      
   
  (define (interpret! interpret lst)
    (let loop
      ((lits lst))
      (if (not (null? lits))
          (begin
            (true! interpret (car lits))
            (loop (cdr lits)))))
    interpret)

  ;; Finding a conflicting clause

(define (find pred lst)
  (cond ((null? lst) #f)
        ((pred (car lst)) (car lst))
        (else (find pred (cdr lst)))))

(define (find-conflict-clause clauses interp)
  (find (lambda (clause)
          (for-all (lambda (lit)
                     (false? interp lit))
                   (literals clause)))
        clauses))

    ;; Finding a unit clause
  
  (define (find-unit-clause clauses interpret)
    (let loop ((clauses clauses))
      (cond
        ((null? clauses) #f)
        ((find-unit (car clauses) interpret) (car clauses))
        (else (loop (cdr clauses))))))

      (define (find-unit clause interp)
      (define cls-siz (clause-size clause))
      (define count-false 0)
      (define latest-literal #f)
      (log-debug "Checking if a clause is unit...")
      (for-each (lambda (literal)
                  (if (false? interp literal)
                      (set! count-false (+ count-false 1)) ; we count the actual occurences of "false"
                      (set! latest-literal literal))) ; we remember the literal not being false
                (literals clause))
      (log-debug "Clause checked.")
      (if (and (= count-false (- cls-siz 1))
               (unknown? interp latest-literal)) ; verify if the clause was not already fully assigned
          latest-literal ; this is the only literal not being assigned yet in the clause
          #f))


  

  (define (BCP clauses interpretation)
    (log-info "Performing BCP with interpretation " (interpret->string interpretation))
    (let ((unit-stack (stack:new)))
      (let loop ()
        (let ((conflict-clause (find-conflict-clause clauses interpretation))
              (unit-clause (find-unit-clause clauses interpretation)))        
          (cond
            (conflict-clause
             (log-info "A conflicting clause was found:" (clause->string conflict-clause))
             (MarkCore unit-stack conflict-clause))
            (unit-clause
             (begin
              (log-info "A unit-clause was found:" (clause->string unit-clause))
              (stack:push! unit-stack unit-clause)
              (toevoeg-interpret (literals unit-clause) interpretation)
               (loop))) 
            (else 'failed))))))

  (define (MarkCore unit-stack conflict-clause)
    (mark! conflict-clause )
    (let loop ((R conflict-clause))
      (if (stack:empty? unit-stack)
          'succeeded
          (let* ((C (stack:pop! unit-stack))
                (resol? (resolve? C R)))
            
            (if resol?
                (begin
                  (log-info "Found resolvable clauses:" (clause->string C) "and " (clause->string R))
                  (mark! C)
                  (loop (resolve R C resol? (negate resol?))))
                (loop R))))))



  (log-info "verifying cdcl-output")
  
  (for-each (lambda (clause) (stack:push! S clause)) (clauses bewijs-formule))

  (if (not (empty-clause? (stack:top S)))
      "invalid"
      (begin
        (mark! (stack:top S))
        (let loop ((S S)
                   (idx 0))
          (if (stack:empty? S)
              "valid"
              (let* ((L (stack:pop! S))
                     (interpret (new-interpret cnf)))
                (log-info "Processing clause: " (clause->string L))
                (if (vector-ref mark idx)
                    (let* ((L_ (negate-clause L))
                          (nieuw-interpret (interpret! interpret (literals L_))))
                      (if (eq? (BCP (append (stack:scheme-list S) (clauses cnf)) nieuw-interpret) 'failed)
                          "invalid"      
                        (loop S (+ idx 1))))
                    (loop S (+ idx 1)))))))))

(define (satisfiable? f interpret)
  (log-info "verifying cdcl-output")
  (if (formula-value f interpret)
      "valid"
      "invalid"))
  



(define (verify-cdcl formule cdcl-output)
  (if (interpretation? cdcl-output)
      (begin
          (log-info "we have a satisfiable formula")
      (satisfiable? formule cdcl-output))
      (begin
          (log-info "wa have a un satisfiable formula")
      (rup formule cdcl-output))))
))