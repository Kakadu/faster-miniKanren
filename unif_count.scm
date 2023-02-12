(define unification_counter 0)
(define clear_counters  (lambda ()
  (set-var-val! unification_counter 0) ))
(define incr_counter    (lambda ()
  (set! unification_counter (+ 1 unification_counter)) ))
(define report_counters (lambda (name)
  (printf "unifications: ~a\n" unification_counter)
  (call-with-output-file name
    (lambda (output-port)
      (fprintf output-port "~a\n"unification_counter)))
      ;; or (write "hello, world" output-port)
  ))

(define (== u v)
  (lambda (st)
    (begin
      (incr_counter)
      (let-values (((S^ added) (unify u v (state-S st))))
        (if S^
          (and-foldl update-constraints (state S^ (state-C st)) added)
          #f)))))
