#lang rosette

(require rosette/lib/angelic)
;; ============================================================
;; CONFIGURATION
;; ============================================================
;; Format: end with " and" or " &" to specify how to display z
; Hello 507! This sentence has and
; Hello family, this sentence has 
; This is for Willem, and
; Cunios! This sentence has and
; What's up Cunios! This sentence has and
; Hey shaun, this pangram contains and
; Hi Bella, this pangram contains &
; Willem, this pangram contains &
(define sentence-prefix-with-separator "This autogram contains and")

;; Parse the prefix to determine separator style
(define (parse-prefix prefix)
  (cond
    [(string-suffix? prefix " and")
     (values (substring prefix 0 (- (string-length prefix) 4)) "and")]
    [(string-suffix? prefix " &")
     (values (substring prefix 0 (- (string-length prefix) 2)) "&")]
    [else
     (error "Prefix must end with ' and' or ' &'")]))

(define-values (base-prefix z-separator) (parse-prefix sentence-prefix-with-separator))

;; ============================================================
;; Number words and letter counting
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

;; Count letters ONLY in the base prefix (without the separator)
(define prefix-counts (count-letters base-prefix))

;; Separators: 25 ", " + 1 ", {z-separator} " + 1 "."
(define separator-text
  (string-append
   (string-join (make-list 25 ",") " ")  ; 25 ", "
   " "
   z-separator
   " ."))
(define separator-counts (count-letters separator-text))

; (displayln (format "Full input: \"~a\"" sentence-prefix-with-separator))
; (displayln (format "Base prefix: \"~a\"" base-prefix))
; (displayln (format "Z separator: \"~a\"" z-separator))
; (displayln "")
; (displayln "Letters in base prefix (before separator):")
; (for ([i (in-range 26)])
;   (when (> (vector-ref prefix-counts i) 0)
;     (displayln (format "  ~a: ~a" (integer->char (+ i 97)) (vector-ref prefix-counts i)))))

; (displayln "")
; (displayln "Letters in separators and punctuation:")
; (for ([i (in-range 26)])
;   (when (> (vector-ref separator-counts i) 0)
;     (displayln (format "  ~a: ~a" (integer->char (+ i 97)) (vector-ref separator-counts i)))))

;; ============================================================
;; Pre-calculate fixed letter values
;; ============================================================

(define fixed-letter-indices (list 0 1 2 3 9 10 12 15 16 25))

(define (calculate-fixed-letter-value letter-idx)
  (define from-labels
    (apply + (for/list ([label-idx (in-range 26)])
               (vector-ref (vector-ref letter-label-counts label-idx) letter-idx))))
  
  (define from-plurals
    (if (= letter-idx 18)  ; 's'
        25  ; 25 plurals (all except position for "one")
        0))
  
  (+ (vector-ref prefix-counts letter-idx)
     (vector-ref separator-counts letter-idx)
     from-labels
     from-plurals))

(define fixed-letter-values
  (for/hash ([idx fixed-letter-indices])
    (values idx (calculate-fixed-letter-value idx))))

; (displayln "")
; (displayln "Pre-calculated fixed letter values:")
; (for ([idx fixed-letter-indices])
;   (displayln (format "  ~a: ~a" 
;                      (integer->char (+ idx 97))
;                      (hash-ref fixed-letter-values idx))))

;; ============================================================
;; Setup symbolic choices
;; ============================================================

(define letter-ranges
  (hash 4  (range 25 36)   ; e
          5  (range 4 10)    ; f
          6  (range 2 8)     ; g
          7  (range 3 10)    ; h
          8  (range 8 20)    ; i
          11 (range 0 7)     ; l
          13 (range 17 29)   ; n
          14 (range 12 18)   ; o
          17 (range 3 9)     ; r
          18 (range 24 31)   ; s
          19 (range 18 25)   ; t
          20 (range 1 7)     ; u
          21 (range 3 9)     ; v
          22 (range 7 14)    ; w
          23 (range 0 6)     ; x
          24 (range 3 6)))   ; y

; (displayln "")
; (displayln "Setting up symbolic choices...")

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

;; ============================================================
;; Generate output sentence
;; ============================================================

(define (generate-sentence numbers)
  (define parts
    (for/list ([num numbers]
               [letter-idx (in-range 26)])
      (define letter (integer->char (+ letter-idx 97)))
      (define word (list-ref number-words-base (- num 1)))
      (if (= num 1)
          (format "~a ~a" word letter)
          (format "~a ~as" word letter))))
  
  ;; Join: first 25 with ", ", then add separator before z
  (define first-25 (take parts 25))
  (define z-part (last parts))
  
  (string-append
   base-prefix
   " "
   (string-join first-25 ", ")
   ", "
   z-separator
   " "
   z-part
   "."))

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
   
  ;  (displayln "Letter counts:")
  ;  (displayln concrete-numbers)
   
  ;  (displayln "")
  ;  (displayln "Per letter:")
  ;  (for ([num concrete-numbers]
  ;        [letter (in-string "abcdefghijklmnopqrstuvwxyz")])
  ;    (displayln (format "~a: ~a" letter num)))
   
   (displayln "")
   (displayln "Full sentence:")
   (displayln (generate-sentence concrete-numbers))]
  
  [(unsat? solution)
   (displayln "")
   (displayln "✗ No solution found")]
  
  [else
   (displayln "")
   (displayln "✗ Timeout")])