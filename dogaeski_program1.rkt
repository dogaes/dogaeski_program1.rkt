#lang racket

;file is a list of length 2 with a number a the second item
;if file, add 1
;if folder, recurse inside
;add everything together


(define disk-complex
  '(root
    (system.sys 500)
    (@archive
     (photo.jpg 400)
     (@backups
      (notes.txt 600)
      (old-logs.zip 200)))
    (users
     (profile.png 100))))


(define (file? item)
  (and (list? item)
       (= (length item) 2)
       (number? (second item))))

(define (count-files disk)
  (define (helper items)
    (cond
      [(empty? items) 0]
      [(file? (first items))
       (+ 1 (helper (rest items)))]
      [else
       (+ (count-files (first items))
          (helper (rest items)))]))
  helper (rest disk))

;return #t if filename exists
(define (find-file name disk)
  (define (helper items)
    (cond
      [(empty? items) #f]
      [(file? (first items))
       (or (equal? name (first (first items)))
           (helper (rest items)))]
      [else
       (or (find-file name (first items))
           (helper (rest items)))]))
  (helper (rest disk)))


(define (compressed-folder? name)
  (and (symbol? name)
       (char=? (string-ref (symbol->string name) 0) #\@)))

(define (total-cost disk depth compressed?)
  (define name (first disk))
  (define contents (rest disk))

  (define new-compressed?
    (if (compressed-folder? name)
        (not compressed?)
        compressed?))

  (define (helper items)
    (cond
      [(empty? items) 0]
      [(file? (first items))
       (let* ([file (first items)]
              [size (second file)]
              [effective (if new-compressed?
                             (/ size 2)
                             size)]
              [cost (+ effective (* depth 10))])
         (+ cost (helper (rest items))))]
      [else
       (+ (total-cost (first items)
                      (+ depth 1)
                      new-compressed?)
          (helper (rest items)))]))
  (helper contents))


;build a list
(define (list-heavy-files threshold disk)
  (define (helper disk depth compressed?)
    (define name (first disk))
    (define contents (rest disk))

    (define new-compressed?
      (if (compressed-folder? name)
          (not compressed?)
          compressed?))

    (define (loop items)
      (cond
        [(empty? items) '()]
        [(file? (first items))
         (let* ([file (first items)]
                [fname (first file)]
                [size (second file)]
                [effective (if new-compressed?
                               (/ size 2)
                               size)]
                [cost (+ effective (* depth 10))])
           (if (> cost threshold)
               (cons fname (loop (rest items)))
               (loop (rest items))))]
        [else
         (append
          (helper (first items)
                  (+ depth 1)
                  new-compressed?)
          (loop (rest items)))]))

    (loop contents))

  (helper disk 0 #f))

;print with indentation
(define (display-tree disk depth)
  (printf "~a~a\n"
          (make-string (* depth 2) #\space)
          (first disk))

  (for-each
   (lambda (item)
     (if (file? item)
         (printf "~a~a (~a)\n"
                 (make-string (* (+ depth 1) 2) #\space)
                 (first item)
                 (second item))
         (display-tree item (+ depth 1))))
   (rest disk)))
          
;check structure if valid
(define (valid-disk? disk)
  (and (list? disk)
       (or (symbol? (first disk))
           (string? (first disk)))
       (andmap
        (lambda (item)
          (cond
            [(file? item) #t]
            [(list? item) (valid-disk? item)]
            [else #f]))
        (rest disk))))
    
                  
                    

;used chat gpt for the structure and debugging



