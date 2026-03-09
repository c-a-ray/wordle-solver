(defpackage :solver-server
  (:use :cl :hunchentoot :solver-views)
  (:import-from :solver-core
                #:determine-suggestions)
  (:import-from :solver-utils
                #:read-file-lines
                #:load-word-frequencies)
  (:import-from :wordle-guess
                #:make-wordle-guess)
  (:export #:start-server #:stop-server))

(in-package :solver-server)

;; State variables
(defparameter *server* nil)
(defparameter *word-list* nil)
(defparameter *words-source* "data/words.txt")
(defparameter *word-frequencies* nil)
(defparameter *word-frequencies-source* "data/words-with-frequencies.csv")
(defparameter *default-suggestions* '("SALET" "SLATE" "RAISE" "CRATE" "IRATE"))

;; Session helpers
(defun get-guess-history ()
  (or (session-value :guess-history) '()))

(defun set-guess-history (history)
  (setf (session-value :guess-history) history))

(defun get-last-guess-number (history)
  (if (null history)
      0
      (loop for (num _) on history by #'cddr
            maximize (if (and (keywordp num)
                              (let ((num-str (symbol-name num)))
                                (every #'digit-char-p (subseq num-str 1))))
                         (parse-integer (subseq (symbol-name num) 1))
                         0))))

(defun update-guess-history (guess guess-number)
  (let* ((history (get-guess-history))
         (last-guess (get-last-guess-number history)))
    (cond
      ((= guess-number (1+ last-guess))
       (let ((new-history (append history (list (intern (format nil ":~D" guess-number) :keyword) guess))))
         (set-guess-history new-history)
         new-history))
      ((> guess-number (1+ last-guess))
       (error "Out of order guess"))
      (t
       (error "Duplicate or invalid guess number")))))

(defun get-suggestions-list (history)
  (determine-suggestions *word-list* history
                         *word-frequencies*))

;; Handlers
(define-easy-handler (home :uri "/") ()
  (start-session)
  (let* ((hist (get-guess-history))
         (last-num (get-last-guess-number hist))
         (suggestions (if hist
                          (get-suggestions-list hist)
                          *default-suggestions*)))
    (render-index
     :history hist
     :suggestions suggestions
     :current-guess-num (1+ last-num))))

(define-easy-handler (reset :uri "/reset") ()
  "Reset game, reload words, return HTML."
  (start-session)
  (setf *word-list* (read-file-lines *words-source*))
  (set-guess-history '())
  (setf (content-type*) "text/html; charset=utf-8")
  (with-output-to-string (*standard-output*)
    (render-game-state '() *default-suggestions* 1 "Game Reset")))

(define-easy-handler (guess :uri "/guess") ()
  "Handle guess via HTMX, return HTML."
  (start-session)
  (setf (content-type*) "text/html; charset=utf-8")
  (let* ((history (get-guess-history))
         (current-guess-num (1+ (get-last-guess-number history)))
         (letters (loop for i from 0 to 4
                        collect (string-upcase (or (post-parameter (format nil "letter-~D" i)) ""))))
         (colors (loop for i from 0 to 4
                       collect (intern (string-upcase (or (post-parameter (format nil "color-~D" i)) "empty")) :keyword))))
    (with-output-to-string (*standard-output*)
      (handler-case
          (cond
            ((some #'(lambda (s) (string= s "")) letters)
             (error "Error: Enter a full word"))
            ((some #'(lambda (c) (eq c :EMPTY)) colors)
             (error "Error: Set colors for all letters (use ↑/↓ keys to cycle color)"))
            (t
             (let* ((word (apply #'concatenate 'string letters))
                    (guess-obj (make-wordle-guess word colors))
                    (new-history (update-guess-history guess-obj current-guess-num))
                    (suggestions (get-suggestions-list new-history)))
               (render-game-state new-history suggestions (1+ current-guess-num) nil))))
        (error (e)
          (render-game-state history
                             (if history (get-suggestions-list history) *default-suggestions*)
                             current-guess-num
                             (format nil "~A" e)
                             :current-letters letters
                             :current-colors colors))))))

;; Lifecycle
(defun start-server (&optional (port 8080))
  (setf *word-list* (read-file-lines *words-source*))
  (setf *word-frequencies* (load-word-frequencies *word-frequencies-source*))

  ;; Stop existing server if running
  (when *server*
    (stop *server*))

  ;; Create new server
  (setf *server* (make-instance 'easy-acceptor
                                :port port
                                :document-root (merge-pathnames "static/"
                                                                (asdf:system-source-directory :wordle-solver))))

  ;; Set up static file handling
  (setf hunchentoot:*dispatch-table*
        (list 'hunchentoot:dispatch-easy-handlers
              (hunchentoot:create-folder-dispatcher-and-handler
               "/static/"
               (merge-pathnames "static/" (asdf:system-source-directory :wordle-solver)))))

  (start *server*)
  (format t "Server started on port ~D.~%" port)
  (format t "Document root: ~A~%"
          (merge-pathnames "static/" (asdf:system-source-directory :wordle-solver))))

(defun stop-server ()
  (when *server*
    (stop *server*)
    (setf *server* nil)
    (format t "Server stopped.~%")))
