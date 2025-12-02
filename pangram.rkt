#lang rosette

(require rosette/lib/angelic)

;; ============================================================
;; CONFIGURATION
;; ============================================================
(define sentence-prefix "I love my girlfriend:")

;; ============================================================
;; Number words and letter counting
;; ============================================================

;; Base number words without 's'
(define number-words-base
  '("one" "two" "three" "four" "five" "six" "seven" "eight" "nine"
    "ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen" "sixteen"
    "seventeen" "eighteen" "nineteen" "twenty" "twentyone" "twentytwo"
    "twentythree" "twentyfour" "twentyfive" "twentysix" "twentyseven"
    "twentyeight" "twentynine" "thirty" "thirtyone" "thirtytwo"
    "thirtythree" "thirtyfour" "thirtyfive" "thirtysix" "thirtyseven"
    "thirtyeight" "thirtynine" "forty" "fortyone" "fortytwo"
    "fortythree" "fortyfour" "fortyfive" "fortysix" "fortyseven"
    "fortyeight" "fortynine" "fifty"))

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

;; Pre-compute how many 's' to add (all except "one" get plural 's')
(define number-needs-s
  (for/vector ([i (in-range 1 51)])
    (if (= i 1) 0 1)))  ; "one a" vs "two as"

;; Letter labels: " a", " b", etc.
(define letter-label-counts
  (for/vector ([label-idx (in-range 26)])
    (define letter-char (string (integer->char (+ label-idx 97))))
    (count-letters (format " ~a" letter-char))))

;; Count letters in prefix and separators
(define prefix-counts (count-letters sentence-prefix))
(define separator-counts (count-letters ", , , , , , , , , , , , , , , , , , , , , , , , , , & ."))

(displayln (format "Prefix: \"~a\"" sentence-prefix))
(displayln "Letters in prefix:")
(for ([i (in-range 26)])
  (when (> (vector-ref prefix-counts i) 0)
    (displayln (format "  ~a: ~a" (integer->char (+ i 97)) (vector-ref prefix-counts i)))))

;; ============================================================
;; Pre-calculate fixed letter values
;; ============================================================

(define fixed-letter-indices (list 0 1 2 3 9 10 12 15 16 25))

(define (calculate-fixed-letter-value letter-idx)
  ;; For fixed letters, count from:
  ;; 1. Prefix
  ;; 2. Separators  
  ;; 3. Letter labels (" a", " b", etc. - 26 of them)
  ;; 4. The 's' from plurals (e.g., "as", "bs", "cs") - but not from "one a"
  
  ;; Count how many times this letter appears across all 26 letter labels
  (define from-labels
    (apply + (for/list ([label-idx (in-range 26)])
               (vector-ref (vector-ref letter-label-counts label-idx) letter-idx))))
  
  ;; For 's', add 25 more (one for each plural except position 0 which is "one")
  (define from-plurals
    (if (= letter-idx 18)  ; 's' is at index 18
        25  ; 25 instances of 's' from plurals
        0))
  
  (+ (vector-ref prefix-counts letter-idx)
     (vector-ref separator-counts letter-idx)
     from-labels
     from-plurals))

(define fixed-letter-values
  (for/hash ([idx fixed-letter-indices])
    (values idx (calculate-fixed-letter-value idx))))

(displayln "")
(displayln "Pre-calculated fixed letter values:")
(for ([idx fixed-letter-indices])
  (displayln (format "  ~a: ~a" 
                     (integer->char (+ idx 97))
                     (hash-ref fixed-letter-values idx))))

;; ============================================================
;; Setup symbolic choices
;; ============================================================

(define letter-ranges
  (hash 4  (range 25 33)   ; e
        5  (range 4 10)    ; f
        6  (append (range 2 6) (range 7 8))  ; g (excluding 6)
        7  (range 3 9)     ; h
        8  (range 8 15)    ; i
        11 (range 0 5)     ; l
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

(displayln "")
(displayln "Setting up symbolic choices...")

(define chosen-numbers
  (for/list ([letter-idx (in-range 26)])
    (cond
      [(hash-has-key? fixed-letter-values letter-idx)
       (hash-ref fixed-letter-values letter-idx)]
      [(hash-has-key? letter-ranges letter-idx)
       (apply choose* (hash-ref letter-ranges letter-idx))]
      [else
       (error "Letter not handled:" letter-idx)])))

;; ============================================================
;; Solve
;; ============================================================

(displayln "Solving...")

(define solution
    (solve
     (begin
       (for ([target-letter-idx (in-range 26)])
         (unless (hash-has-key? fixed-letter-values target-letter-idx)
           
           ;; 1. From prefix
           (define from-prefix (vector-ref prefix-counts target-letter-idx))
           
           ;; 2. From separators
           (define from-separators (vector-ref separator-counts target-letter-idx))
           
           ;; 3. From base number words
           (define from-number-words
             (apply + (for/list ([num chosen-numbers])
                        (vector-ref (vector-ref number-word-letter-counts (- num 1))
                                    target-letter-idx))))
           
           ;; 4. From letter labels (26 of them)
           (define from-labels
             (apply + (for/list ([label-idx (in-range 26)])
                        (vector-ref (vector-ref letter-label-counts label-idx) 
                                    target-letter-idx))))
           
           ;; 5. From plural 's' - count how many numbers != 1
           (define from-plurals
             (if (= target-letter-idx 18)  ; 's' at index 18
                 (apply + (for/list ([num chosen-numbers]
                                     [label-idx (in-range 26)])
                            (if (= num 1) 0 1)))  ; Add 1 's' if num != 1
                 0))
           
           (define total (+ from-prefix from-separators from-number-words 
                           from-labels from-plurals))
           (define claimed (list-ref chosen-numbers target-letter-idx))
           
           (assert (= total claimed)))))))

;; ============================================================
;; Display results
;; ============================================================

(cond
  [(sat? solution)
   (displayln "")
   (displayln "✓ SOLUTION FOUND!")
   (displayln "")
   (define concrete-numbers
     (for/list ([num chosen-numbers])
       (evaluate num solution)))
   (displayln "Letter counts:")
   (displayln concrete-numbers)]
  
  [(unsat? solution)
   (displayln "")
   (displayln "✗ No solution found")
   (displayln "Expected: (4 1 2 1 30 6 5 7 11 1 1 2 2 18 15 2 1 5 27 18 2 7 8 2 3 1)")]
  
  [else
   (displayln "")
   (displayln "✗ Timeout")])