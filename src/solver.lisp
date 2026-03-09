(defpackage :solver-core
  (:use :cl)
  (:import-from :wordle-guess
                #:guess-char
                #:guess-color)
  (:export #:determine-suggestions))

(in-package :solver-core)

(defun simulate-feedback (guess secret)
  "Simulate the Wordle color feedback for GUESS against SECRET.
Returns a list of 5 keywords (:green :yellow :gray)."
  (let ((result (make-array 5 :initial-element :gray))
        (secret-used (make-array 5 :initial-element nil)))
    ;; First pass: mark greens
    (loop for i from 0 below 5
          when (char-equal (char guess i) (char secret i))
            do (setf (aref result i) :green
                     (aref secret-used i) t))
    ;; Second pass: mark yellows
    (loop for i from 0 below 5
          when (not (eql (aref result i) :green))
            do (loop for j from 0 below 5
                     when (and (not (aref secret-used j))
                               (char-equal (char guess i) (char secret j)))
                       do (setf (aref result i) :yellow
                                (aref secret-used j) t)
                       and return nil))
    (coerce result 'list)))

(defun feedback-key (feedback)
  "Convert a feedback list to a compact integer key for hashing.
Each color is 2 bits: green=0, yellow=1, gray=2. 5 positions = 10 bits."
  (loop for color in feedback
        for shift from 0 by 2
        sum (ash (ecase color (:green 0) (:yellow 1) (:gray 2)) shift)))

(defun compute-entropy (guess candidates)
  "Compute the expected information gain (entropy) of GUESS against CANDIDATES.
Higher entropy means the guess better partitions the remaining candidates."
  (let ((partition-counts (make-hash-table :test #'eql))
        (n (length candidates)))
    (when (zerop n) (return-from compute-entropy 0.0))
    ;; Count how many candidates fall into each feedback pattern
    (dolist (secret candidates)
      (let ((key (feedback-key (simulate-feedback guess secret))))
        (incf (gethash key partition-counts 0))))
    ;; H = -sum(p * log2(p))
    (let ((entropy 0.0d0))
      (maphash (lambda (key count)
                 (declare (ignore key))
                 (let ((p (/ (float count 1.0d0) n)))
                   (decf entropy (* p (log p 2)))))
               partition-counts)
      entropy)))

(defun plural-p (word)
  "Heuristic: return T if WORD looks like a plural (ends in S but not SS)."
  (let ((len (length word)))
    (and (> len 1)
         (char-equal (char word (1- len)) #\S)
         (not (char-equal (char word (- len 2)) #\S)))))

(defun unique-letter-count (word)
  "Count the number of distinct letters in WORD."
  (length (remove-duplicates word :test #'char-equal)))

(defun determine-suggestions (words guess-history freq-table)
  "Return top 25 candidate words ranked by a composite score.
Early game (many candidates): prioritize entropy and letter diversity.
Late game (few candidates): prioritize frequency and likelihood.
Plurals are demoted."
  (let* ((candidates (get-candidates words guess-history))
         (n-candidates (length candidates)))
    (when (zerop n-candidates)
      (return-from determine-suggestions nil))
    ;; For very small candidate sets, just rank by frequency with plural demotion
    (if (<= n-candidates 2)
        (let ((sorted (sort (copy-list candidates) #'>
                            :key (lambda (w)
                                   (let ((freq (or (gethash w freq-table) 0)))
                                     (if (plural-p w) (floor freq 10) freq))))))
          (loop for word in (subseq sorted 0 (min 25 (length sorted)))
                collect (string-upcase word)))
        ;; For larger sets, compute entropy-based scores
        (let* ((score-words
                 ;; When there are many candidates, only score the top candidates
                 ;; by frequency to keep computation reasonable
                 (if (> n-candidates 500)
                     (let ((by-freq (sort (copy-list candidates) #'>
                                          :key (lambda (w) (or (gethash w freq-table) 0)))))
                       (subseq by-freq 0 (min 300 (length by-freq))))
                     candidates))
               (max-freq (loop for w in candidates
                               maximize (or (gethash w freq-table) 0)))
               (scored
                 (loop for word in score-words
                       for entropy = (compute-entropy word candidates)
                       for freq = (or (gethash word freq-table) 0)
                       for norm-freq = (if (> max-freq 0)
                                           (/ (float freq 1.0d0) max-freq)
                                           0.0d0)
                       for unique-bonus = (/ (float (unique-letter-count word) 1.0d0) 5.0d0)
                       for plural-penalty = (if (plural-p word) 0.5d0 1.0d0)
                       ;; Stay entropy-heavy until candidates are very few.
                       ;; >5 candidates: still narrowing down, maximize information
                       ;; ≤5 candidates: close enough to guess, favor common words
                       for entropy-weight = (cond
                                              ((> n-candidates 5) 0.7d0)
                                              (t 0.2d0))
                       for freq-weight = (- 1.0d0 entropy-weight)
                       for score = (* plural-penalty
                                      (+ (* entropy-weight entropy)
                                         (* freq-weight norm-freq)
                                         (* 0.1d0 unique-bonus)))
                       collect (cons score word))))
          (setf scored (sort scored #'> :key #'car))
          (loop for (score . word) in (subseq scored 0 (min 25 (length scored)))
                collect (string-upcase word))))))

(defun get-candidates (words guess-history)
  "Return a list of candidates by filtering WORDS based on GUESS-HISTORY."
  (loop for word in words
        when (every (lambda (guess)
                      (possible-solution word guess))
                    (loop for (num guess) on guess-history by #'cddr
                          collect guess))
          collect word))

(defun count-required (char previous-guess)
  "Count how many times CHAR appears as green or yellow in PREVIOUS-GUESS."
  (loop for i from 0 below 5
        count (and (char-equal char (guess-char previous-guess i))
                   (member (guess-color previous-guess i) '(:green :yellow)))))

(defun count-occurrences (char word)
  "Count occurrences of CHAR in WORD (case-insensitive)."
  (count char word :test #'char-equal))

(defun possible-solution (word previous-guess)
  "Check if WORD is a possible solution based on PREVIOUS-GUESS.
Handles duplicate letters correctly: a gray letter means no MORE instances
beyond those marked green/yellow, not that the letter is entirely absent."
  (loop for i from 0 below 5
        for guessed-char = (guess-char previous-guess i)
        for color = (guess-color previous-guess i)
        for word-char = (char word i)
        always (cond
                 ((eql color :green)
                  (char-equal guessed-char word-char))
                 ((eql color :yellow)
                  (let ((required (count-required guessed-char previous-guess)))
                    (and (not (char-equal guessed-char word-char))
                         (>= (count-occurrences guessed-char word) required))))
                 ((eql color :gray)
                  (let ((required (count-required guessed-char previous-guess)))
                    (if (> required 0)
                        ;; Letter appears elsewhere as green/yellow: word must have
                        ;; exactly that many, no more
                        (and (not (char-equal guessed-char word-char))
                             (= (count-occurrences guessed-char word) required))
                        ;; Letter is only gray: must not appear at all
                        (not (find guessed-char word :test #'char-equal)))))
                 (t nil))))
