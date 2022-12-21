(include "mk-vicare.scm")
(include "mk.scm")



; > (expand '(lambda (u v) (fresh (tmp) (== u v))))
; (lambda (#{u jki7acz1xqjgoe74py1r88qyj-35}
;          #{v jki7acz1xqjgoe74py1r88qyj-36})
;   (lambda (#{st jki7acz1xqjgoe74py1r88qyj-37})
;     (lambda ()
;       (let ([#{scope jki7acz1xqjgoe74py1r88qyj-38} (subst-scope
;                                                      (state-S
;                                                        #{st jki7acz1xqjgoe74py1r88qyj-37}))])
;         (let ([#{tmp jki7acz1xqjgoe74py1r88qyj-39} (var #{scope jki7acz1xqjgoe74py1r88qyj-38})])
;           ((== #{u jki7acz1xqjgoe74py1r88qyj-35}
;                #{v jki7acz1xqjgoe74py1r88qyj-36})
;             #{st jki7acz1xqjgoe74py1r88qyj-37}))))))


;(expand '(get "/user" pass1 pass2 pass3 pass4 pass5 user))
(defrel (hd xs h) (fresh (tmp) (== xs `(,h . ,tmp))))

(include "../src_lisps/list-display.scm")

(list-display (run* (q) (hd '(1 2 3) q )))


(defrel (appendo l s out)
  (conde
    [(== '() l) (== s out)]
    [(fresh (a d res)
        (== `(,a . ,d) l)
        (== `(,a . ,res) out)
        (appendo d s res))]))


(list-display (run* (q r) (appendo q r '(1 2 3))))
