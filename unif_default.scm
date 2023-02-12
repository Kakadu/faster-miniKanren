(define report_counters (lambda (name) 1))

(define (== u v)
  (lambda (st)
    (begin
      (let-values (((S^ added) (unify u v (state-S st))))
        (if S^
          (and-foldl update-constraints (state S^ (state-C st)) added)
          #f)))))
