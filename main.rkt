#lang racket

(define (open-file filepath)
  (define content (file->string filepath))
  content)

(define markdown (open-file "test.txt"))

(define (parse-content input)
  (map (lambda (m)
         (if (car m)
             (cons (car m) (cadr m))  ; @tag{value} -> ("tag" . "value")
             (cons "p" (caddr m))))   ; plain text  -> ("p" . "text")
       (regexp-match* #px"@([\\w.-]+)\\{([^}]*)\\}|([^@]+)" input
                      #:match-select cdr))) 

(define (render-html content)
  (let ([title (cdr (assoc "title" content))]
        [body (filter (lambda (p) (equal? (car p) "p")) content)])
    (printf "<html>~n\t<head>~n\t\t<title>~a</title>~n\t</head>~n~n\t<body>~n\t" title)
    (for-each (lambda (p) (printf "<p>~a</p>" (cdr p))) body)
    (printf "</body></html>")))

(render-html (parse-content markdown))
