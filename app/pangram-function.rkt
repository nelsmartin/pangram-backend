#lang rosette

(require rosette/lib/angelic)

;; ============================================================
;; Number words and letter counting (constants)
;; ============================================================

(define number-words-base
  '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine"
  "ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen" "sixteen"
  "seventeen" "eighteen" "nineteen" "twenty" "twenty-one" "twenty-two"
  "twenty-three" "twenty-four" "twenty-five" "twenty-six" "twenty-seven"
  "twenty-eight" "twenty-nine" "thirty" "thirty-one" "thirty-two"
  "thirty-three" "thirty-four" "thirty-five" "thirty-six" "thirty-seven"
  "thirty-eight" "thirty-nine" "forty" "forty-one" "forty-two"
  "forty-three" "forty-four" "forty-five" "forty-six" "forty-seven"
  "forty-eight" "forty-nine" "fifty"))

(define (count-letters str)
  (define counts (make-vector 26 0))
  (for ([ch (in-string (string-downcase str))])
    (when (char-alphabetic? ch)
      (define idx (- (char->integer ch) (char->integer #\a)))
      (vector-set! counts idx (+ 1 (vector-ref counts idx)))))
  counts)

;; Pre-compute letter counts for base number words
(define number-word-letter-counts
  (for/vector ([word number-words-base])
    (count-letters word)))

;; Letter labels: " a", " b", etc.
(define letter-label-counts
  (for/vector ([label-idx (in-range 26)])
    (define letter-char (string (integer->char (+ label-idx 97))))
    (count-letters (format " ~a" letter-char))))

;; ============================================================
;; Main solver function
;; ============================================================

(define (solve-pangram sentence-prefix-with-separator)
  ;; Parse the prefix to determine separator style
  (define-values (base-prefix z-separator)
    (cond
      [(string-suffix? sentence-prefix-with-separator " and")
       (values (substring sentence-prefix-with-separator 0 
                         (- (string-length sentence-prefix-with-separator) 4)) 
               "and")]
      [(string-suffix? sentence-prefix-with-separator " &")
       (values (substring sentence-prefix-with-separator 0 
                         (- (string-length sentence-prefix-with-separator) 2)) 
               "&")]
      [else
       (error "Prefix must end with ' and' or ' &'")]))
  
  ;; Count letters in prefix and separators
  (define prefix-counts (count-letters base-prefix))
  
  (define separator-text
    (string-append
     (string-join (make-list 25 ",") " ")
     " "
     z-separator
     " ."))
  (define separator-counts (count-letters separator-text))
  
  ;; Pre-calculate fixed letter values
  (define fixed-letter-indices (list 0 1 2 3 9 10 12 15 16 25))
  
  (define (calculate-fixed-letter-value letter-idx)
    (define from-labels
      (apply + (for/list ([label-idx (in-range 26)])
                 (vector-ref (vector-ref letter-label-counts label-idx) letter-idx))))
    
    (define from-plurals
      (if (= letter-idx 18) 25 0))
    
    (+ (vector-ref prefix-counts letter-idx)
       (vector-ref separator-counts letter-idx)
       from-labels
       from-plurals))
  
  (define fixed-letter-values
    (for/hash ([idx fixed-letter-indices])
      (values idx (calculate-fixed-letter-value idx))))
  
  ;; Setup symbolic choices
  (define letter-ranges
    (hash 4  (range 25 34)   ; e
          5  (range 4 10)    ; f
          6  (range 2 8)     ; g
          7  (range 3 10)    ; h
          8  (range 8 15)    ; i
          11 (range 0 7)     ; l
          13 (range 17 24)   ; n
          14 (range 12 18)   ; o
          17 (range 3 9)     ; r
          18 (range 24 31)   ; s
          19 (range 18 25)   ; t
          20 (range 1 7)     ; u
          21 (range 3 9)     ; v
          22 (range 7 14)    ; w
          23 (range 0 6)     ; x
          24 (range 3 6)))   ; y
  
  (define chosen-numbers
    (for/list ([letter-idx (in-range 26)])
      (cond
        [(hash-has-key? fixed-letter-values letter-idx)
         (hash-ref fixed-letter-values letter-idx)]
        [(hash-has-key? letter-ranges letter-idx)
         (apply choose* (hash-ref letter-ranges letter-idx))]
        [else
         (error "Letter not handled:" letter-idx)])))
  
  ;; Solve
  (define solution
    (solve
     (begin
       (for ([target-letter-idx (in-range 26)])
         (unless (hash-has-key? fixed-letter-values target-letter-idx)
           
           (define from-prefix (vector-ref prefix-counts target-letter-idx))
           (define from-separators (vector-ref separator-counts target-letter-idx))
           
           (define from-number-words
             (apply + (for/list ([num chosen-numbers])
                        (vector-ref (vector-ref number-word-letter-counts (- num 1))
                                    target-letter-idx))))
           
           (define from-labels
             (apply + (for/list ([label-idx (in-range 26)])
                        (vector-ref (vector-ref letter-label-counts label-idx) 
                                    target-letter-idx))))
           
           (define from-plurals
             (if (= target-letter-idx 18)
                 (apply + (for/list ([num chosen-numbers]
                                     [label-idx (in-range 26)])
                            (if (= num 1) 0 1)))
                 0))
           
           (define total (+ from-prefix from-separators from-number-words 
                           from-labels from-plurals))
           (define claimed (list-ref chosen-numbers target-letter-idx))
           
           (assert (= total claimed)))))))
  
  ;; Return result
  (cond
    [(sat? solution)
     (for/list ([num chosen-numbers])
       (evaluate num solution))]
    [else
     "No solution found"]))

;; ============================================================
;; Provide the function
;; ============================================================

(provide solve-pangram)

;; Example usage (comment out for library use):
(module+ main
  (define result (solve-pangram "This pangram contains &"))
  (displayln result))