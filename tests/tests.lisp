(in-package #:idsmall/tests)

(defparameter *timestamps*
  '(0 1 3661 2208988800 3993000000 4294967295)
  "Universal times spanning the epoch, ordinary dates, and the modulus edge.")

(defparameter *malformed-identifiers*
  '(nil
    42
    ""
    "131Xcb"
    "131Xcbii"
    "131Xcb0"
    "131XcbO"
    "131XcbI"
    "131Xcbl"
    "1-31Xcb"
    "13-1Xcbi"
    "1-31Xcb0")
  "Values that are neither canonical nor display identifiers.")

(defun tests--encoding ()
  "Test that integers and timestamp identifiers encode as Base58."
  (dolist (case '((0 "1")
                  (58 "21")
                  (#x100000000 "7YXq9H")
                  (#xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff
                   "JEKNVnkbo3jma5nREBBJCDoXFVeKkD56V3xKrvRmWxFG")))
    (destructuring-bind (value expected) case
      (test-assert (string= (integer->base58 value) expected)
                   (format nil "~D encodes as ~S" value expected))))
  (test-assert (signals identifier-error (integer->base58 -1))
               "a negative integer cannot be encoded")
  (dolist (timestamp *timestamps*)
    (let ((identifiers
            (loop for seed-index below (identifier-base)
                  collect (identifier-from-seed timestamp seed-index))))
      (test-assert (every #'identifier-p identifiers)
                   "every seed encodes one canonical identifier")
      (test-assert (every (lambda (identifier)
                            (= (length identifier) (identifier-length)))
                          identifiers)
                   "every identifier has the canonical width")
      (test-assert (= (length (remove-duplicates identifiers :test #'string=))
                      (identifier-base))
                   "seeds produce distinct identifiers for one timestamp")))
  (test-assert (string= (identifier-from-seed 1000 5)
                        (identifier-from-seed (+ 1000 #x100000000) 5))
               "timestamps reduce modulo two to the thirty-second")
  (test-assert (not (string= (identifier-from-seed 1000 5)
                             (identifier-from-seed 1001 5)))
               "adjacent seconds encode distinct identifiers for one seed")
  (test-assert (signals identifier-error (identifier-from-seed 1000 -1))
               "a negative seed index is rejected")
  (test-assert (signals identifier-error
                 (identifier-from-seed 1000 (identifier-base)))
               "a seed index at the radix is rejected")
  (test-assert (signals identifier-error (identifier-from-seed -1 0))
               "a negative timestamp is rejected")
  nil)

(defun tests--forms ()
  "Exercise the canonical predicate, normalization, and the display form."
  (let* ((canonical (identifier-from-seed 3993000000 7))
         (displayed (identifier-display canonical)))
    (test-assert (identifier-p canonical)
                 "a generated identifier is canonical")
    (test-assert (= (length displayed) (1+ (identifier-length)))
                 "the display form adds one character")
    (test-assert (char= (char displayed 1) #\-)
                 "the display form hyphenates after the seed")
    (test-assert (string= (subseq displayed 0 1) (subseq canonical 0 1))
                 "the display form preserves the seed character")
    (test-assert (string= (identifier-normalize displayed) canonical)
                 "normalization recovers the canonical form")
    (test-assert (string= (identifier-normalize canonical) canonical)
                 "normalization accepts an already canonical identifier")
    (test-assert (string= (identifier-display displayed) displayed)
                 "the display form is idempotent"))
  (dolist (value *malformed-identifiers*)
    (test-assert (not (identifier-p value))
                 (format nil "~S is not canonical" value))
    (test-assert (signals identifier-error (identifier-normalize value))
                 (format nil "normalizing ~S signals" value))
    (test-assert (signals identifier-error (identifier-display value))
                 (format nil "displaying ~S signals" value)))
  nil)

(defun tests--decoding ()
  "Exercise seed and timestamp recovery from encoded identifiers."
  (dolist (timestamp *timestamps*)
    (loop for seed-index below (identifier-base)
          for identifier = (identifier-from-seed timestamp seed-index)
          do (test-assert (= (identifier-seed-index identifier) seed-index)
                          "an identifier reports the seed that encoded it")
             (test-assert (= (identifier-timestamp identifier) timestamp)
                          "an identifier decodes to the timestamp that encoded it")))
  (test-assert (= (identifier-timestamp
                   (identifier-display (identifier-from-seed 3993000000 3)))
                  3993000000)
               "decoding accepts the display form")
  (test-assert (= (identifier-timestamp (identifier-from-seed #x100000001 0))
                  1)
               "decoding recovers a wrapped timestamp modulo the bound")
  (dolist (value *malformed-identifiers*)
    (test-assert (signals identifier-error (identifier-timestamp value))
                 (format nil "decoding ~S signals" value))
    (test-assert (signals identifier-error (identifier-seed-index value))
                 (format nil "reading the seed of ~S signals" value)))
  (test-assert (signals identifier-error (identifier-timestamp "zzzzzzz"))
               "a suffix above the unsigned 32-bit bound is rejected")
  nil)

(defun tests--allocation ()
  "Exercise seeded probing, the occupancy callback, and exhaustion."
  (let ((timestamp 3993000000))
    (let ((*random-index-function* (constantly 0)))
      (test-assert (string= (identifier-generate :timestamp timestamp)
                            (identifier-from-seed timestamp 0))
                   "allocation starts from the seed the entropy source returns")
      (identifier-clear-reservations)
      (test-assert
       (string= (identifier-generate
                 :timestamp            timestamp
                 :reserved-identifiers (list (identifier-from-seed timestamp 0)))
                (identifier-from-seed timestamp 1))
       "a reserved identifier is skipped")
      (identifier-clear-reservations)
      (test-assert
       (string= (identifier-generate
                 :timestamp timestamp
                 :reserved-identifiers
                 (list (identifier-display (identifier-from-seed timestamp 0))))
                (identifier-from-seed timestamp 1))
       "a display form reserves its canonical identifier")
      (identifier-clear-reservations)
      (test-assert (string= (identifier-generate
                             :timestamp            timestamp
                             :reserved-identifiers (list "nonsense" nil 42))
                            (identifier-from-seed timestamp 0))
                   "values that are not identifiers cannot reserve a seed")
      (identifier-clear-reservations)
      (let* ((allocated (identifier-generate :timestamp timestamp))
             (original  (copy-seq allocated)))
        (setf (char allocated 0) #\2)
        (test-assert (identifier-reserved-p original)
                     "editing the returned string cannot change a reservation")
        (test-assert (string= (identifier-generate :timestamp timestamp)
                              (identifier-from-seed timestamp 1))
                     "probing skips the original identifier until release")
        (test-assert (identifier-release original)
                     "a copy of the original identifier releases the reservation"))
      (identifier-clear-reservations)
      (test-assert
       (string= (identifier-generate
                 :timestamp  timestamp
                 :occupied-p (lambda (candidate)
                               (string= candidate
                                        (identifier-from-seed timestamp 0))))
                (identifier-from-seed timestamp 1))
       "the occupancy callback excludes a candidate")
      (identifier-clear-reservations))
    (let ((*random-index-function* (constantly (1- (identifier-base)))))
      (test-assert
       (string= (identifier-generate
                 :timestamp timestamp
                 :reserved-identifiers
                 (list (identifier-from-seed timestamp (1- (identifier-base)))))
                (identifier-from-seed timestamp 0))
       "probing wraps from the highest seed to the lowest")
      (identifier-clear-reservations))
    (let ((*random-index-function* (constantly (identifier-base))))
      (test-assert (signals identifier-error
                     (identifier-generate :timestamp timestamp))
                   "an out-of-range entropy result is rejected"))
    (let ((identifiers (loop repeat (identifier-base)
                             collect (identifier-generate :timestamp timestamp))))
      (test-assert (= (length (remove-duplicates identifiers :test #'string=))
                      (identifier-base))
                   "one second allocates every seed exactly once")
      (test-assert (handler-case
                       (progn (identifier-generate :timestamp timestamp) nil)
                     (identifier-space-exhausted (condition)
                       (= (identifier-space-exhausted-timestamp condition)
                          timestamp)))
                   "exhausting a second reports the timestamp")
      (test-assert (every #'identifier-reserved-p identifiers)
                   "an allocated identifier is reserved")
      (test-assert (every #'identifier-reserved-p
                          (mapcar #'identifier-display identifiers))
                   "a reservation is recognized through the display form")
      (test-assert (every #'identifier-release identifiers)
                   "releasing a reservation reports that one existed")
      (test-assert (notany #'identifier-release identifiers)
                   "releasing twice reports that none remained")))
  (let* ((*random-state* (make-random-state t))
         (reference      (make-random-state *random-state*)))
    (loop repeat 10 do (identifier-release (identifier-generate)))
    (test-assert (= (random most-positive-fixnum) (random most-positive-fixnum reference))
                 "default seed selection does not consume caller randomness"))
  (let ((identifier (identifier-generate :namespace :alpha)))
    (test-assert (identifier-reserved-p identifier :namespace :alpha)
                 "an identifier is reserved within its own namespace")
    (test-assert (not (identifier-reserved-p identifier :namespace :beta))
                 "reservations do not leak between namespaces")
    (identifier-clear-reservations))
  (let* ((before     (get-universal-time))
         (identifier (identifier-generate))
         (after      (get-universal-time)))
    (test-assert (<= before (identifier-timestamp identifier) after)
                 "allocation defaults to the current universal time"))
  (identifier-clear-reservations)
  nil)

(defun tests--matching ()
  "Exercise fragment matching over identifiers and foreign names."
  (let* ((first      (identifier-from-seed 3993000000 7))
         (second     (identifier-from-seed 3993000001 7))
         (third      (identifier-from-seed 3993000002 9))
         (candidates (list first second third "legacy-session-one" "LEGACY-two" "1-31Xcb0"))
         (cases
           (list
            (list "1-31Xcb0" '("1-31Xcb0")
                  "invalid Base58 in a display-shaped name keeps its literal text")
            (list first (list first) "a canonical identifier matches itself alone")
            (list (identifier-display first) (list first)
                  "a display identifier matches its canonical member alone")
            (list (string-downcase (identifier-display first)) (list first)
                  "case is ignored when no exact member exists")
            (list (subseq first 1 4) (list first)
                  "a substring selects the one member containing it")
            (list (subseq (identifier-display first) 0 3)
                  (remove-if-not (lambda (candidate)
                                   (and (identifier-p candidate)
                                        (char= (char candidate 0) (char first 0))))
                                 candidates)
                  "a display-shaped prefix drops its hyphen and lists every member starting so")
            (list "legacy" (list "legacy-session-one" "LEGACY-two")
                  "foreign names match on their own text without regard to case")
            (list "LEGACY-two" (list "LEGACY-two")
                  "an exact foreign name is the only match")
            (list "" nil "an empty fragment matches nothing")
            (list "zzzz" nil "an absent fragment matches nothing"))))
    (test-assert (not (string= (subseq first 1 4) (subseq second 1 4)))
                 "the test identifiers differ in their matched substring")
    (dolist (case cases)
      (destructuring-bind (fragment expected description) case
        (test-assert (equal (identifier-match fragment candidates) expected)
                     description)))
    (test-assert (equal (identifier-match (subseq first 1 4)
                                          (list (cons first :one) (cons second :two))
                                          :key #'first)
                        (list (cons first :one)))
                 "a key function reads the identifier of each member")
    (test-assert (null (identifier-match first (list 42 nil)))
                 "members without a string identifier never match"))
  nil)

(defun tests--selection ()
  "Exercise exact-first, case-sensitive selection of arbitrary identifiers."
  (dolist (case '(("abc" ("abc-more" "abc") "abc")
                  ("abc-" ("abc-more" "abc") "abc-more")
                  ("ABC" ("abc-more") nil)
                  ("bc" ("abc-more") nil)
                  ("a-b" ("ab") nil)
                  ("abcd" ("abc") nil)
                  ("" ("abc" "abd") nil)
                  ("" ("abc" "") "")
                  ("missing" () nil)
                  ("猫" ("猫alpha") "猫alpha")))
    (destructuring-bind (reference identifiers expected) case
      (test-assert (equal expected (identifier-select reference identifiers))
                   (format nil "~S selects ~S from ~S" reference expected identifiers))))
  (let ((entities (list (cons "alpha-more" :long) (cons "alpha" :exact))))
    (test-assert (eq (second entities) (identifier-select "alpha" entities :key #'first))
                 "an exact keyed entity takes priority over a longer identifier")
    (test-assert (eq (first entities) (identifier-select "alpha-" entities :key #'first))
                 "a unique keyed prefix returns the original entity"))
  (let ((entities (list (cons "alpine" :first) (cons "alpha" :second))))
    (test-assert
     (handler-case
         (progn (identifier-select "al" entities :key #'first) nil)
       (identifier-ambiguity (condition)
         (and (string= (identifier-ambiguity-reference condition) "al")
              (equal (identifier-ambiguity-identifiers condition) '("alpine" "alpha")))))
     "typed ambiguity contains the reference and ordered matching identifiers"))
  (test-assert (null (identifier-select "a" '(nil "ab") :key (lambda (entity) (or entity "a"))))
               "an exact NIL entity takes priority over a longer keyed identifier")
  nil)

(defun tests--references ()
  "Exercise distinguishing prefixes, exact priority, and minimum lengths."
  (dolist (case '(("alphabet" ("alphabet" "alpine") 1 "alph")
                  ("al" ("alpha" "al") 1 "al")
                  ("ALPHA" ("ALPHA" "alpha") 1 "A")
                  ("abcdefghi" ("abcdefghi" "zz") 7 "abcdefg")
                  ("abcdefghi" ("abcdefghi" "abcdefgz") 7 "abcdefgh")
                  ("abcdefgh-1" ("abcdefgh-1" "abcdefgh-2") 7 "abcdefgh-1")
                  ("short" ("short") 7 "short")
                  ("longer" ("longer") 20 "longer")
                  ("absent" ("other") 1 "absent")
                  ("" ("") 1 "")))
    (destructuring-bind (identifier identifiers minimum-length expected) case
      (test-assert (string= expected (identifier-reference identifier identifiers
                                                         :minimum-length minimum-length))
                   (format nil "~S has distinguishing reference ~S at minimum ~D"
                           identifier expected minimum-length))))
  (test-assert (string= "abcdefg" (identifier-reference "abcdefghi" '("abcdefghi")))
               "the default minimum length is seven")
  (dolist (minimum '(0 -1 "1"))
    (test-assert (signals type-error (identifier-reference "id" '("id") :minimum-length minimum))
                 "the minimum length must be a positive integer"))
  nil)

(defun run-tests ()
  "Run every idsmall regression test."
  (setf *test-count* 0)
  (tests--encoding)
  (tests--forms)
  (tests--decoding)
  (tests--allocation)
  (tests--matching)
  (tests--selection)
  (tests--references)
  (format t "~&~:D idsmall tests passed.~%" *test-count*)
  nil)
